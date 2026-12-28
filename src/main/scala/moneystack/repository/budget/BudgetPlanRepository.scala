package moneystack.repository.budget

import java.time.LocalDate

import zio.*

import moneystack.model.budget.*
import moneystack.repository.budget.BudgetColumnCodecs.{given, *}
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Budgets (with category limits), recurring transactions, objectives and automation rules, per
  * owner.
  */
final class BudgetPlanRepository(database: CommonDatabase) {

  import BudgetPlanRepository.*

  /**
    * `owner`'s income and expenses from `from` to `to` that came back at least
    * `RecurringTransactionSuggestions.MinCount` times, on days of their own and for about the same
    * amount, the most frequent first. Without those that a recurring transaction recorded, or that
    * are one already, stopped or not: the user knows about it.
    */
  def recurringTransactionCandidates(
      owner: Subject,
      walletIds: List[WalletId],
      from: LocalDate,
      to: LocalDate
  ): UIO[List[RecurringTransactionCandidate]] =
    if (walletIds.isEmpty) ZIO.succeed(Nil)
    else
      database.connect(
        sql"""WITH dated AS (
                SELECT t.id, t.wallet_id, t.kind, t.payee_id, t.title, t.category_id, t.amount_minor, t.tx_date,
                       coalesce(t.payee_id::text, lower(t.title)) AS name
                FROM budget.transactions t
                WHERE t.wallet_id = ANY($walletIds) AND t.owner_id = $owner AND t.tx_date BETWEEN $from AND $to
                  AND t.kind IN ('income', 'expense') AND t.recurring_transaction_id IS NULL
              ), spaced AS (
                SELECT d.*, d.tx_date - lag(d.tx_date) OVER (PARTITION BY d.wallet_id, d.kind, d.name
                                                             ORDER BY d.tx_date, d.id) AS gap
                FROM dated d
              ), repeated AS (
                SELECT s.wallet_id, s.kind, s.payee_id,
                       (array_agg(s.title ORDER BY s.tx_date DESC))[1] AS title,
                       (array_agg(s.category_id ORDER BY s.tx_date DESC))[1] AS category_id,
                       (array_agg(s.amount_minor ORDER BY s.tx_date DESC))[1] AS amount_minor,
                       max(s.tx_date) AS last_date, count(*)::int4 AS times,
                       min(s.gap) AS shortest_gap, max(s.gap) AS longest_gap
                FROM spaced s
                GROUP BY s.wallet_id, s.kind, s.payee_id, s.name
                HAVING count(*) >= ${RecurringTransactionSuggestions.MinCount} AND min(s.gap) > 0
                   AND max(s.gap) - min(s.gap) <= $MaxGapDifference AND max(s.amount_minor) / 2 <= min(s.amount_minor)
              )
              SELECT r.wallet_id, r.kind, r.payee_id, r.title, r.category_id, r.amount_minor, r.last_date, r.times,
                     r.shortest_gap, r.longest_gap
              FROM repeated r
              WHERE NOT EXISTS (
                SELECT 1 FROM budget.recurring_transactions p
                WHERE p.wallet_id = r.wallet_id AND p.tx_kind = r.kind
                  AND (p.payee_id = r.payee_id OR lower(p.title) = lower(r.title))
              )
              ORDER BY r.times DESC, r.last_date DESC, r.title, r.wallet_id, r.kind LIMIT $MaxRepeated"""
          .query[RecurringTransactionCandidate]
          .run()
          .toList
      )

  def createBudget(budget: Budget): UIO[Budget] =
    database.transact {
      val budgetRow = BudgetRow.of(budget)
      val _         = sql"INSERT INTO budget.budgets ($BudgetColumns) VALUES ($budgetRow)".update.run()
      budget.categoryLimits.foreach(l =>
        sql"INSERT INTO budget.category_limits (budget_id, category_id, amount_minor) VALUES (${budget.id}, $l)".update
          .run()
      )
      budget
    }

  def budgets(owner: Subject): UIO[List[Budget]] =
    database.transact {
      val budgetRows =
        sql"SELECT $BudgetColumns FROM budget.budgets WHERE owner_id = $owner ORDER BY pinned DESC, name"
          .query[BudgetRow]
          .run()
      val limits =
        sql"""SELECT l.budget_id, l.category_id, l.amount_minor FROM budget.category_limits l
                         JOIN budget.budgets b ON b.id = l.budget_id WHERE b.owner_id = $owner"""
          .query[(BudgetId, CategoryLimit)]
          .run()
      val byBudget = limits.groupMap(_._1)(_._2)
      budgetRows.toList.map(r => r.toBudget(byBudget.get(r.id).fold(Nil)(_.toList)))
    }

  def deleteBudget(owner: Subject, budgetId: BudgetId): UIO[Boolean] =
    database.connect(
      sql"DELETE FROM budget.budgets WHERE id = $budgetId AND owner_id = $owner".update.run() > 0
    )

  /**
    * Notes and rollover resets of `owner`'s budgets.
    */
  def periodMarks(owner: Subject): UIO[List[BudgetPeriodMark]] =
    database.connect(
      sql"""SELECT p.budget_id, p.period_start, p.note, p.rollover_reset FROM budget.budget_periods p
            JOIN budget.budgets b ON b.id = p.budget_id WHERE b.owner_id = $owner"""
        .query[BudgetPeriodMark]
        .run()
        .toList
    )

  /**
    * Sets the note, keeping the rollover reset.
    */
  def setPeriodNote(
      budgetId: BudgetId,
      start: LocalDate,
      note: Option[String]
  ): UIO[BudgetPeriodMark] =
    database.connect(
      sql"""INSERT INTO budget.budget_periods (budget_id, period_start, note) VALUES ($budgetId, $start, $note)
            ON CONFLICT (budget_id, period_start) DO UPDATE SET note = EXCLUDED.note RETURNING $PeriodMarkColumns"""
        .returning[BudgetPeriodMark]
        .run()
        .head
    )

  /**
    * Sets the rollover reset, keeping the note.
    */
  def setRolloverReset(
      budgetId: BudgetId,
      start: LocalDate,
      reset: Boolean
  ): UIO[BudgetPeriodMark] =
    database.connect(
      sql"""INSERT INTO budget.budget_periods (budget_id, period_start, rollover_reset) VALUES ($budgetId, $start, $reset)
            ON CONFLICT (budget_id, period_start) DO UPDATE SET rollover_reset = EXCLUDED.rollover_reset
            RETURNING $PeriodMarkColumns""".returning[BudgetPeriodMark].run().head
    )

  def createRecurringTransaction(
      recurringTransaction: RecurringTransaction
  ): UIO[RecurringTransaction] =
    database.connect(
      sql"INSERT INTO budget.recurring_transactions ($RecurringTransactionColumns) VALUES ($recurringTransaction) RETURNING $RecurringTransactionColumns"
        .returning[RecurringTransaction]
        .run()
        .head
    )

  def recurringTransactions(owner: Subject): UIO[List[RecurringTransaction]] =
    database.connect(
      sql"SELECT $RecurringTransactionColumns FROM budget.recurring_transactions WHERE owner_id = $owner ORDER BY title"
        .query[RecurringTransaction]
        .run()
        .toList
    )

  def setRecurringTransactionActive(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId,
      active: Boolean
  ): UIO[Option[RecurringTransaction]] =
    database.connect(
      sql"UPDATE budget.recurring_transactions SET active = $active WHERE id = $recurringTransactionId AND owner_id = $owner RETURNING $RecurringTransactionColumns"
        .returning[RecurringTransaction]
        .run()
        .headOption
    )

  /**
    * Moves occurrence `index`, if it is still the next one, to another day, or back to its own with
    * `None`.
    */
  def moveNext(
      owner: Subject,
      recurringTransactionId: RecurringTransactionId,
      index: Int,
      to: Option[LocalDate]
  ): UIO[Option[RecurringTransaction]] =
    database.connect(
      sql"""UPDATE budget.recurring_transactions SET moved_to = $to WHERE id = $recurringTransactionId AND owner_id = $owner AND next_index = $index
            RETURNING $RecurringTransactionColumns"""
        .returning[RecurringTransaction]
        .run()
        .headOption
    )

  def createObjective(objective: Objective): UIO[Objective] =
    database.connect(
      sql"INSERT INTO budget.objectives ($ObjectiveColumns) VALUES ($objective) RETURNING $ObjectiveColumns"
        .returning[Objective]
        .run()
        .head
    )

  def objectives(owner: Subject): UIO[List[Objective]] =
    database.connect(
      sql"SELECT $ObjectiveColumns FROM budget.objectives WHERE owner_id = $owner ORDER BY archived, name"
        .query[Objective]
        .run()
        .toList
    )

  def setObjectiveArchived(
      owner: Subject,
      objectiveId: ObjectiveId,
      archived: Boolean
  ): UIO[Option[Objective]] =
    database.connect(
      sql"UPDATE budget.objectives SET archived = $archived WHERE id = $objectiveId AND owner_id = $owner RETURNING $ObjectiveColumns"
        .returning[Objective]
        .run()
        .headOption
    )

  def createRule(rule: Rule): UIO[Rule] =
    database.connect(
      sql"INSERT INTO budget.rules ($RuleColumns) VALUES ($rule) RETURNING $RuleColumns"
        .returning[Rule]
        .run()
        .head
    )

  def rules(owner: Subject): UIO[List[Rule]] =
    database.connect(
      sql"SELECT $RuleColumns FROM budget.rules WHERE owner_id = $owner ORDER BY position, created_at"
        .query[Rule]
        .run()
        .toList
    )

  def deleteRule(owner: Subject, ruleId: RuleId): UIO[Boolean] =
    database.connect(
      sql"DELETE FROM budget.rules WHERE id = $ruleId AND owner_id = $owner".update.run() > 0
    )

  /**
    * Adds to the rules' match counts, in one transaction.
    */
  def recordMatches(counts: Map[RuleId, Long]): UIO[Unit] = {
    val positive = counts.filter(_._2 > 0)
    // In id order, so two runs at once lock the rows in the same order and can't deadlock.
    ZIO
      .unless(positive.isEmpty)(
        database.transact(positive.toList.sortBy(_._1.value).foreach { (ruleId, count) =>
          sql"UPDATE budget.rules SET match_count = match_count + $count WHERE id = $ruleId".update
            .run()
        })
      )
      .unit
  }

}

object BudgetPlanRepository {

  // More than any of the rhythms in `RecurringTransactionSuggestions` allows
  private val MaxGapDifference = 14

  // Of the groups, before the ones without a rhythm are left out
  private val MaxRepeated = 1_000

  /**
    * In the order of [[BudgetColumnCodecs.BudgetRow]]'s fields.
    */
  private val BudgetColumns = SqlLiteral(
    """id, owner_id, name, amount_minor, currency, recurrence, period_length, start_date, end_date, wallet_ids, category_ids,
       excluded_category_ids, income, rollover, pinned, archived, created_at"""
  )

  private val PeriodMarkColumns = SqlLiteral("budget_id, period_start, note, rollover_reset")

  private val RecurringTransactionColumns = SqlLiteral(
    """id, owner_id, kind, title, wallet_id, tx_kind, amount_minor, category_id, payee_id, note, frequency, every,
       start_date, end_date, max_occurrences, auto_pay, remind_days_before, next_index, active, created_at, last_day_of_month, moved_to"""
  )

  private val ObjectiveColumns = SqlLiteral(
    "id, owner_id, kind, name, target_minor, currency, due_date, counterparty, archived, created_at"
  )

  private val RuleColumns = SqlLiteral(
    "id, owner_id, name, position, enabled, match_all, conditions, actions, match_count, created_at"
  )

  /**
    * Moves a recurring transaction on to occurrence `next` inside the caller's transaction, if it
    * is still at `expected`: of two requests recording the same occurrence, only one moves it.
    */
  def advance(recurringTransactionId: RecurringTransactionId, expected: Int, next: Int)(using
      DbTx
  ): Boolean =
    sql"UPDATE budget.recurring_transactions SET next_index = $next, moved_to = NULL WHERE id = $recurringTransactionId AND next_index = $expected".update
      .run() > 0

  /**
    * [[advance]] for several recurring transactions, each from its expected occurrence to its next
    * one; answers those that moved. A recurring transaction that was stopped in the meantime stays
    * where it is. The rows are locked in the order of their ids, so that two runs can't deadlock.
    */
  def advanceAll(
      steps: List[(RecurringTransactionId, Int, Int)]
  )(using DbTx): Set[RecurringTransactionId] = {
    val (recurringTransactionIds, expected, next) = steps.unzip3
    val _                                         =
      sql"SELECT id FROM budget.recurring_transactions WHERE id = ANY($recurringTransactionIds) ORDER BY id FOR NO KEY UPDATE"
        .query[RecurringTransactionId]
        .run()
    sql"""UPDATE budget.recurring_transactions s SET next_index = step.next, moved_to = NULL
          FROM unnest($recurringTransactionIds, $expected, $next) AS step(id, expected, next)
          WHERE s.id = step.id AND s.next_index = step.expected AND s.active RETURNING s.id"""
      .returning[RecurringTransactionId]
      .run()
      .toSet
  }

  val layer: URLayer[CommonDatabase, BudgetPlanRepository] = ZLayer.derive[BudgetPlanRepository]

}
