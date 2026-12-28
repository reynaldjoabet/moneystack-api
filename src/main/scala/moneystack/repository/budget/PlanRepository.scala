package moneystack.repository.budget

import java.time.LocalDate

import zio.{Schedule as _, *}

import moneystack.model.budget.*
import moneystack.repository.budget.BudgetColumnCodecs.{given, *}
import resourceserver.infra.CommonDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Budgets (with category limits), schedules, objectives and automation rules, per owner.
  */
final class PlanRepository(database: CommonDatabase) {

  import PlanRepository.*

  /**
    * `owner`'s income and expenses from `from` to `to` that came back at least
    * `ScheduleSuggestions.MinCount` times, on days of their own and for about the same amount, the
    * most frequent first. Without those that a schedule recorded, or that have a schedule, also one
    * that is stopped: the user knows about it.
    */
  def repeatedTransactions(
      owner: Subject,
      walletIds: List[WalletId],
      from: LocalDate,
      to: LocalDate
  ): UIO[List[RepeatedTransactions]] =
    if (walletIds.isEmpty) ZIO.succeed(Nil)
    else
      database.connect(
        sql"""WITH dated AS (
                SELECT t.id, t.wallet_id, t.kind, t.payee_id, t.title, t.category_id, t.amount_minor, t.tx_date,
                       coalesce(t.payee_id::text, lower(t.title)) AS name
                FROM budget.transactions t
                WHERE t.wallet_id = ANY($walletIds) AND t.owner_id = $owner AND t.tx_date BETWEEN $from AND $to
                  AND t.kind IN ('income', 'expense') AND t.schedule_id IS NULL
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
                HAVING count(*) >= ${ScheduleSuggestions.MinCount} AND min(s.gap) > 0
                   AND max(s.gap) - min(s.gap) <= $MaxGapDifference AND max(s.amount_minor) / 2 <= min(s.amount_minor)
              )
              SELECT r.wallet_id, r.kind, r.payee_id, r.title, r.category_id, r.amount_minor, r.last_date, r.times,
                     r.shortest_gap, r.longest_gap
              FROM repeated r
              WHERE NOT EXISTS (
                SELECT 1 FROM budget.schedules p
                WHERE p.wallet_id = r.wallet_id AND p.tx_kind = r.kind
                  AND (p.payee_id = r.payee_id OR lower(p.title) = lower(r.title))
              )
              ORDER BY r.times DESC, r.last_date DESC, r.title, r.wallet_id, r.kind LIMIT $MaxRepeated"""
          .query[RepeatedTransactions]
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

  def createSchedule(schedule: Schedule): UIO[Schedule] =
    database.connect(
      sql"INSERT INTO budget.schedules ($ScheduleColumns) VALUES ($schedule) RETURNING $ScheduleColumns"
        .returning[Schedule]
        .run()
        .head
    )

  def schedules(owner: Subject): UIO[List[Schedule]] =
    database.connect(
      sql"SELECT $ScheduleColumns FROM budget.schedules WHERE owner_id = $owner ORDER BY title"
        .query[Schedule]
        .run()
        .toList
    )

  def setScheduleActive(
      owner: Subject,
      scheduleId: ScheduleId,
      active: Boolean
  ): UIO[Option[Schedule]] =
    database.connect(
      sql"UPDATE budget.schedules SET active = $active WHERE id = $scheduleId AND owner_id = $owner RETURNING $ScheduleColumns"
        .returning[Schedule]
        .run()
        .headOption
    )

  /**
    * Moves occurrence `index`, if it is still the next one, to another day, or back to its own with
    * `None`.
    */
  def moveNext(
      owner: Subject,
      scheduleId: ScheduleId,
      index: Int,
      to: Option[LocalDate]
  ): UIO[Option[Schedule]] =
    database.connect(
      sql"""UPDATE budget.schedules SET moved_to = $to WHERE id = $scheduleId AND owner_id = $owner AND next_index = $index
            RETURNING $ScheduleColumns""".returning[Schedule].run().headOption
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

object PlanRepository {

  // More than any of the rhythms in `ScheduleSuggestions` allows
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

  private val ScheduleColumns = SqlLiteral(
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
    * Moves a schedule on to occurrence `next` inside the caller's transaction, if it is still at
    * `expected`: of two requests recording the same occurrence, only one moves it.
    */
  def advance(scheduleId: ScheduleId, expected: Int, next: Int)(using DbTx): Boolean =
    sql"UPDATE budget.schedules SET next_index = $next, moved_to = NULL WHERE id = $scheduleId AND next_index = $expected".update
      .run() > 0

  /**
    * [[advance]] for several schedules, each from its expected occurrence to its next one; answers
    * those that moved. A schedule that was stopped in the meantime stays where it is. The rows are
    * locked in the order of their ids, so that two runs can't deadlock.
    */
  def advanceAll(steps: List[(ScheduleId, Int, Int)])(using DbTx): Set[ScheduleId] = {
    val (scheduleIds, expected, next) = steps.unzip3
    val _                             =
      sql"SELECT id FROM budget.schedules WHERE id = ANY($scheduleIds) ORDER BY id FOR NO KEY UPDATE"
        .query[ScheduleId]
        .run()
    sql"""UPDATE budget.schedules s SET next_index = step.next, moved_to = NULL
          FROM unnest($scheduleIds, $expected, $next) AS step(id, expected, next)
          WHERE s.id = step.id AND s.next_index = step.expected AND s.active RETURNING s.id"""
      .returning[ScheduleId]
      .run()
      .toSet
  }

  val layer: URLayer[CommonDatabase, PlanRepository] = ZLayer.derive[PlanRepository]

}
