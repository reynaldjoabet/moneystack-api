package moneystack.repository.budget

import java.time.LocalDate

import zio.*

import moneystack.model.budget.*
import moneystack.model.error.BudgetError
import moneystack.model.money.CurrencyCode
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * Budgets (with category limits), recurring transactions, objectives and automation rules, per
  * owner.
  */
final class BudgetPlanRepository(database: UserDatabase) {

  import BudgetPlanRepository.*

  /**
    * `owner`'s income and expenses from `from` to `to` that came back at least
    * `RecurringTransactionSuggestions.MinCount` times with one of its rhythms, the most frequent
    * first. Three of four gaps have to be close to the usual one, so one payment that was missed or
    * made twice doesn't matter.
    *
    * Those of one payee or title are taken together if they have a rhythm. If not, they can be
    * several things, such as two plans of one company: then each of about the same amount is looked
    * at by itself, and then each of exactly the same.
    *
    * Without what a recurring transaction recorded or has taken over, and what is like it, or like
    * a recurring transaction, stopped or not, or like something the user rejected: they know about
    * it.
    */
  def repeatedTransactionGroups(
      owner: Subject,
      budgetAccountIds: List[BudgetAccountId],
      from: LocalDate,
      to: LocalDate
  ): UIO[List[RepeatedTransactionGroup]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else {
      val (shortestGaps, longestGaps) = RecurringTransactionSuggestions.gapRanges.unzip
      database.readAs(owner)(
        sql"""WITH unlinked AS (
                SELECT t.id, t.account_id, t.kind, t.payee_id, t.title, t.category_id, t.amount_minor, t.tx_date,
                       CASE WHEN t.payee_id IS NULL THEN ${plainTitle(
            "t.title"
          )} ELSE t.payee_id::text END AS payee_or_title
                FROM budget.transactions t
                WHERE t.account_id = ANY($budgetAccountIds) AND t.owner_id = $owner AND t.tx_date BETWEEN $from AND $to
                  AND t.kind IN ('income', 'expense') AND t.recurring_transaction_id IS NULL
              ), counted AS (
                -- `payee_number` stands for the account, the kind and the payee or title: comparing numbers is faster
                SELECT n.*, count(*) OVER same_payee AS transaction_count,
                       max(n.amount_minor) OVER same_payee / 2 <= min(n.amount_minor) OVER same_payee AS close_amounts,
                       count(*) OVER (PARTITION BY n.payee_number, n.amount_minor) AS equal_count,
                       lag(n.amount_minor) OVER (PARTITION BY n.payee_number ORDER BY n.amount_minor, n.id) AS next_lower_amount
                FROM (SELECT u.*, dense_rank() OVER (ORDER BY u.account_id, u.kind, u.payee_or_title COLLATE "C") AS payee_number
                      FROM unlinked u) AS n
                WINDOW same_payee AS (PARTITION BY n.payee_number)
              ), amounts_numbered AS (
                -- Similar amounts have the same number: a new one starts more than a quarter above the amount below it
                SELECT c.*, count(*) FILTER (WHERE c.amount_minor::numeric * 4 > c.next_lower_amount::numeric * 5)
                              OVER (PARTITION BY c.payee_number ORDER BY c.amount_minor, c.id) AS similar_amount_number
                FROM counted c
                WHERE c.transaction_count >= ${RecurringTransactionSuggestions.MinCount}
              ), split AS (
                -- Each transaction three times: with all of its payee or title, with similar amounts, with equal amounts
                -- Without those that are too few, or too different, to repeat
                SELECT n.id, n.payee_number, n.amount_minor, n.tx_date, way.split_level, way.split_key
                FROM (SELECT a.*, count(*) OVER (PARTITION BY a.payee_number, a.similar_amount_number) AS similar_count
                      FROM amounts_numbered a) AS n
                CROSS JOIN LATERAL
                  (VALUES (1, 0::int8, n.close_amounts), (2, n.similar_amount_number, n.similar_count >= ${RecurringTransactionSuggestions.MinCount}),
                          (3, n.amount_minor, n.equal_count >= ${RecurringTransactionSuggestions.MinCount})) AS way(split_level, split_key, possible)
                WHERE way.possible
              ), spaced AS (
                SELECT x.*, x.tx_date - lag(x.tx_date) OVER (PARTITION BY x.payee_number, x.split_level, x.split_key
                                                             ORDER BY x.tx_date, x.id) AS gap
                FROM split x
              ), repeated AS (
                SELECT s.payee_number, s.split_level,
                       (array_agg(s.id ORDER BY s.tx_date DESC, s.id DESC))[1] AS newest_id,
                       min(s.amount_minor) AS lowest_amount, max(s.amount_minor) AS highest_amount,
                       min(s.tx_date) AS first_date, max(s.tx_date) AS last_date, count(*)::int4 AS transaction_count,
                       array_agg(s.gap) FILTER (WHERE s.gap > 0) AS gaps,
                       percentile_disc(0.5) WITHIN GROUP (ORDER BY s.gap) FILTER (WHERE s.gap > 0) AS usual_gap,
                       (array_agg(s.id ORDER BY s.tx_date DESC, s.id DESC) FILTER (WHERE s.gap IS DISTINCT FROM 0))
                         [1:${RecurringTransactionSuggestions.MaxTransactions}] AS transaction_ids
                FROM spaced s
                GROUP BY s.payee_number, s.split_level, s.split_key
                HAVING count(*) >= ${RecurringTransactionSuggestions.MinCount} AND max(s.amount_minor) / 2 <= min(s.amount_minor)
              ), steady AS (
                SELECT r.*, usual.shortest_gap, usual.longest_gap
                FROM repeated r CROSS JOIN LATERAL (
                  SELECT count(*) AS gap_count, min(g.gap) AS shortest_gap, max(g.gap) AS longest_gap
                  FROM unnest(r.gaps) AS g(gap)
                  -- A day for something weekly, five for something monthly, and never more than six
                  WHERE abs(g.gap - r.usual_gap) <= least(greatest(r.usual_gap / 6, 1), 6)
                ) AS usual
                WHERE usual.gap_count >= ${RecurringTransactionSuggestions.MinCount - 1}
                  AND usual.gap_count * 4 >= cardinality(r.gaps) * 3
                  AND EXISTS (SELECT 1 FROM unnest($shortestGaps, $longestGaps) AS rhythm(shortest, longest)
                              WHERE usual.shortest_gap >= rhythm.shortest AND usual.longest_gap <= rhythm.longest)
              ), one_plan AS (
                -- Two amounts that each have a rhythm in the same months are two plans. When a price goes up, the new
                -- amount only starts after the old one
                SELECT s.*, newest.account_id, newest.kind, newest.payee_id, newest.title, newest.category_id, newest.amount_minor
                FROM steady s JOIN budget.transactions newest ON newest.id = s.newest_id
                WHERE s.split_level = 3 OR NOT EXISTS (
                  SELECT 1 FROM steady cheaper JOIN steady dearer
                    ON dearer.payee_number = cheaper.payee_number AND dearer.split_level = 3
                      AND dearer.lowest_amount > cheaper.lowest_amount
                      AND dearer.first_date < cheaper.last_date AND cheaper.first_date < dearer.last_date
                  WHERE cheaper.payee_number = s.payee_number AND cheaper.split_level = 3
                    AND cheaper.lowest_amount >= s.lowest_amount AND dearer.highest_amount <= s.highest_amount)
              ), known_plans AS (
                SELECT account_id, tx_kind AS kind, payee_id, ${plainTitle(
            "title"
          )} AS plain_title, amount_minor
                FROM budget.recurring_transactions WHERE account_id = ANY($budgetAccountIds)
                UNION
                SELECT account_id, tx_kind, payee_id, ${plainTitle("title")}, amount_minor
                FROM budget.rejected_recurring_transactions WHERE account_id = ANY($budgetAccountIds)
                UNION
                SELECT account_id, kind, payee_id, ${plainTitle("title")}, amount_minor
                FROM budget.transactions
                WHERE account_id = ANY($budgetAccountIds) AND tx_date BETWEEN $from AND $to AND recurring_transaction_id IS NOT NULL
              )
              SELECT p.account_id, p.kind, p.payee_id, p.title, p.category_id, p.amount_minor, p.last_date,
                     p.transaction_count, p.shortest_gap, p.longest_gap, p.transaction_ids
              FROM one_plan p
              WHERE NOT EXISTS (
                SELECT 1 FROM one_plan whole
                WHERE whole.payee_number = p.payee_number
                  AND whole.split_level < p.split_level
                  AND whole.lowest_amount <= p.lowest_amount AND whole.highest_amount >= p.highest_amount
              ) AND NOT EXISTS (
                SELECT 1 FROM known_plans known
                WHERE known.account_id = p.account_id AND known.kind = p.kind
                  AND (known.payee_id = p.payee_id OR known.plain_title = ${plainTitle("p.title")})
                  AND known.amount_minor::numeric * 5 >= p.lowest_amount::numeric * 4
                  AND known.amount_minor::numeric * 4 <= p.highest_amount::numeric * 5
              )
              ORDER BY p.transaction_count DESC, p.last_date DESC, p.title, p.account_id, p.kind, p.amount_minor
              LIMIT $MaxGroups"""
          .query[RepeatedTransactionGroup]
          .run()
          .toList
      )
    }

  /**
    * Remembers what the user doesn't want suggested; the one that is there if it was rejected
    * before.
    */
  def rejectRecurringTransaction(
      rejectedRecurringTransaction: RejectedRecurringTransaction
  ): UIO[RejectedRecurringTransaction] =
    database.transactAs(rejectedRecurringTransaction.ownerId)(
      sql"""INSERT INTO budget.rejected_recurring_transactions ($RejectedRecurringTransactionColumns)
            VALUES ($rejectedRecurringTransaction)
            ON CONFLICT (account_id, tx_kind, payee_id, title, amount_minor) DO UPDATE SET title = EXCLUDED.title
            RETURNING $RejectedRecurringTransactionColumns"""
        .returning[RejectedRecurringTransaction]
        .run()
        .head
    )

  /**
    * The newest first.
    */
  def rejectedRecurringTransactions(
      owner: Subject,
      limit: Int
  ): UIO[List[RejectedRecurringTransaction]] =
    database.readAs(owner)(
      sql"""SELECT $RejectedRecurringTransactionColumns FROM budget.rejected_recurring_transactions
            WHERE owner_id = $owner ORDER BY created_at DESC, id LIMIT $limit"""
        .query[RejectedRecurringTransaction]
        .run()
        .toList
    )

  /**
    * Lets it be suggested again; false if it wasn't rejected.
    */
  def restoreRejectedRecurringTransaction(
      owner: Subject,
      rejectedRecurringTransactionId: RejectedRecurringTransactionId
  ): UIO[Boolean] =
    database.transactAs(owner)(
      sql"""DELETE FROM budget.rejected_recurring_transactions
            WHERE id = $rejectedRecurringTransactionId AND owner_id = $owner""".update.run() > 0
    )

  def createBudget(budget: Budget): UIO[Budget] =
    database.transactAs(budget.ownerId) {
      val savedBudget =
        sql"""INSERT INTO budget.budgets ($BudgetColumns, $BudgetStateColumns)
              VALUES (${budget.id}, ${budget.ownerId}, ${budget.name}, ${budget.amountMinor}, ${budget.currency},
                      ${budget.recurrence}, ${budget.periodLength}, ${budget.startDate}, ${budget.endDate},
                      ${budget.budgetAccountIds}, ${budget.categoryIds}, ${budget.excludedCategoryIds},
                      ${budget.income}, ${budget.rollover}, ${budget.pinned}, ${budget.archived}, ${budget.createdAt})
              RETURNING $BudgetColumns, ${budget.categoryLimits}::jsonb, $BudgetStateColumns"""
          .returning[Budget]
          .run()
          .head
      budget.categoryLimits.foreach(l =>
        sql"INSERT INTO budget.category_limits (budget_id, category_id, amount_minor) VALUES (${budget.id}, $l)".update
          .run()
      )
      savedBudget
    }

  def budgets(owner: Subject): UIO[List[Budget]] =
    database.readAs(owner)(
      sql"""SELECT $BudgetColumns,
                   (SELECT coalesce(jsonb_agg(jsonb_build_object('categoryId', l.category_id, 'amountMinor', l.amount_minor)
                                              ORDER BY l.category_id), '[]')
                    FROM budget.category_limits l WHERE l.budget_id = b.id),
                   $BudgetStateColumns
            FROM budget.budgets b WHERE owner_id = $owner ORDER BY pinned DESC, name"""
        .query[Budget]
        .run()
        .toList
    )

  def deleteBudget(owner: Subject, budgetId: BudgetId): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM budget.budgets WHERE id = $budgetId AND owner_id = $owner".update.run() > 0
    )

  /**
    * Notes and rollover resets of `owner`'s budgets.
    */
  def periodMarks(owner: Subject): UIO[List[BudgetPeriodMark]] =
    database.readAs(owner)(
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
      user: Subject,
      budgetId: BudgetId,
      start: LocalDate,
      note: Option[String]
  ): UIO[BudgetPeriodMark] =
    database.transactAs(user)(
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
      user: Subject,
      budgetId: BudgetId,
      start: LocalDate,
      reset: Boolean
  ): UIO[BudgetPeriodMark] =
    database.transactAs(user)(
      sql"""INSERT INTO budget.budget_periods (budget_id, period_start, rollover_reset) VALUES ($budgetId, $start, $reset)
            ON CONFLICT (budget_id, period_start) DO UPDATE SET rollover_reset = EXCLUDED.rollover_reset
            RETURNING $PeriodMarkColumns""".returning[BudgetPeriodMark].run().head
    )

  /**
    * With `pastTransactionIds`, which become part of it, each due on the day it was paid. All of
    * them, or nothing is made.
    */
  def createRecurringTransaction(
      recurringTransaction: RecurringTransaction,
      pastTransactionIds: List[TransactionId]
  ): IO[BudgetError, RecurringTransaction] =
    database.transactOrRollbackAs(recurringTransaction.ownerId) {
      val savedRecurringTransaction =
        sql"INSERT INTO budget.recurring_transactions ($RecurringTransactionColumns) VALUES ($recurringTransaction) RETURNING $RecurringTransactionColumns"
          .returning[RecurringTransaction]
          .run()
          .head
      if (pastTransactionIds.isEmpty) Right(savedRecurringTransaction)
      else linkPast(recurringTransaction, pastTransactionIds).map(_ => savedRecurringTransaction)
    }

  def recurringTransactions(owner: Subject): UIO[List[RecurringTransaction]] =
    database.readAs(owner)(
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
    database.transactAs(owner)(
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
    database.transactAs(owner)(
      sql"""UPDATE budget.recurring_transactions SET moved_to = $to WHERE id = $recurringTransactionId AND owner_id = $owner AND next_index = $index
            RETURNING $RecurringTransactionColumns"""
        .returning[RecurringTransaction]
        .run()
        .headOption
    )

  def createObjective(objective: Objective): UIO[Objective] =
    database.transactAs(objective.ownerId)(
      sql"INSERT INTO budget.objectives ($ObjectiveColumns) VALUES ($objective) RETURNING $ObjectiveColumns"
        .returning[Objective]
        .run()
        .head
    )

  def objectives(owner: Subject): UIO[List[Objective]] =
    database.readAs(owner)(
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
    database.transactAs(owner)(
      sql"UPDATE budget.objectives SET archived = $archived WHERE id = $objectiveId AND owner_id = $owner RETURNING $ObjectiveColumns"
        .returning[Objective]
        .run()
        .headOption
    )

  def createRule(rule: Rule): UIO[Rule] =
    database.transactAs(rule.ownerId)(
      sql"INSERT INTO budget.rules ($RuleColumns) VALUES ($rule) RETURNING $RuleColumns"
        .returning[Rule]
        .run()
        .head
    )

  def rules(owner: Subject): UIO[List[Rule]] =
    database.readAs(owner)(
      sql"SELECT $RuleColumns FROM budget.rules WHERE owner_id = $owner ORDER BY position, created_at"
        .query[Rule]
        .run()
        .toList
    )

  def deleteRule(owner: Subject, ruleId: RuleId): UIO[Boolean] =
    database.transactAs(owner)(
      sql"DELETE FROM budget.rules WHERE id = $ruleId AND owner_id = $owner".update.run() > 0
    )

  /**
    * Adds to the rules' match counts, in one transaction.
    */
  def recordMatches(user: Subject, counts: Map[RuleId, Long]): UIO[Unit] = {
    val positiveCounts = counts.filter((_, count) => count > 0)
    // In id order, so two runs at once lock the rows in the same order and can't deadlock.
    ZIO
      .unless(positiveCounts.isEmpty)(
        database.transactAs(user)(positiveCounts.toList.sortBy((ruleId, _) => ruleId.value).foreach {
          (ruleId, count) =>
            sql"UPDATE budget.rules SET match_count = match_count + $count WHERE id = $ruleId".update
              .run()
        })
      )
      .unit
  }

}

object BudgetPlanRepository {

  /**
    * Of all owners, in the order of their ids, each with the currency of its account. For the
    * worker that reminds of payments.
    *
    * @param after
    *   the last one of the page before
    */
  def activeRecurringTransactions(
      after: Option[RecurringTransactionId],
      limit: Int
  )(using DbCon): List[(RecurringTransaction, CurrencyCode)] = {
    val following =
      after.fold(sql"")(recurringTransactionId => sql"AND id > $recurringTransactionId")
    sql"""SELECT $RecurringTransactionColumns, (SELECT currency FROM budget.accounts WHERE id = account_id)
          FROM budget.recurring_transactions WHERE active $following ORDER BY id LIMIT $limit"""
      .query[(RecurringTransaction, CurrencyCode)]
      .run()
      .toList
  }

  /**
    * A transaction that may become a payment of a new recurring transaction.
    */
  private final case class PastTransaction(id: TransactionId, date: LocalDate, canBeLinked: Boolean)
      derives DbCodec

  // Before the groups that have stopped are left out
  private val MaxGroups = 1_000

  // Before and after the category limits, in the order of `Budget`'s fields
  private val BudgetColumns = SqlLiteral(
    """id, owner_id, name, amount_minor, currency, recurrence, period_length, start_date, end_date, account_ids, category_ids,
       excluded_category_ids, income, rollover"""
  )

  private val BudgetStateColumns = SqlLiteral("pinned, archived, created_at")

  private val PeriodMarkColumns = SqlLiteral("budget_id, period_start, note, rollover_reset")

  private val RecurringTransactionColumns = SqlLiteral(
    """id, owner_id, kind, title, account_id, tx_kind, amount_minor, category_id, payee_id, note, frequency, every,
       start_date, end_date, max_occurrences, auto_pay, remind_days_before, next_index, active, created_at, last_day_of_month, moved_to"""
  )

  private val RejectedRecurringTransactionColumns = SqlLiteral(
    "id, owner_id, account_id, tx_kind, payee_id, title, amount_minor, created_at"
  )

  /**
    * The title in `column` in lower case, without what a bank changes in it each time: dates,
    * numbers of six digits or more, and signs. The whole title if nothing else is in it.
    */
  private def plainTitle(column: String): SqlLiteral = SqlLiteral(
    s"""coalesce(nullif(trim(regexp_replace(regexp_replace(lower($column),
          '\\d{1,4}[/.-]\\d{1,2}[/.-]\\d{1,4}|\\d{6,}', ' ', 'g'), '[\\s#*/.,:;_()-]+', ' ', 'g')), ''), lower($column))"""
  )

  private val ObjectiveColumns = SqlLiteral(
    "id, owner_id, kind, name, target_minor, currency, due_date, counterparty, archived, created_at"
  )

  private val RuleColumns = SqlLiteral(
    "id, owner_id, name, position, enabled, match_all, conditions, actions, match_count, created_at"
  )

  /**
    * Makes `transactionIds` payments of `recurringTransaction` inside the caller's transaction.
    * Refused if one isn't the owner's, or can't have been a payment of it.
    */
  private def linkPast(
      recurringTransaction: RecurringTransaction,
      transactionIds: List[TransactionId]
  )(using DbTx): Either[BudgetError, Unit] = {
    val distinctTransactionIds = transactionIds.distinct
    // Locked in the order of their ids, so that two requests can't deadlock
    val pastTransactions =
      sql"""SELECT id, tx_date, kind = ${recurringTransaction.txKind} AND recurring_transaction_id IS NULL
                                AND tx_date < ${recurringTransaction.startDate}
            FROM budget.transactions
            WHERE id = ANY($distinctTransactionIds) AND account_id = ${recurringTransaction.budgetAccountId}
              AND owner_id = ${recurringTransaction.ownerId}
            ORDER BY id FOR NO KEY UPDATE"""
        .query[PastTransaction]
        .run()
    val foundTransactionIds = pastTransactions.map(_.id).toSet
    distinctTransactionIds.find(!foundTransactionIds(_)) match {
      case Some(missingTransactionId) =>
        Left(BudgetError.TransactionNotFound(missingTransactionId))
      case None if !pastTransactions.forall(_.canBeLinked) =>
        Left(
          BudgetError.Invalid(
            "past transactions are of the same kind, before the start, and of no recurring transaction yet"
          )
        )
      case None if pastTransactions.map(_.date).distinct.size < pastTransactions.size =>
        Left(BudgetError.Invalid("past transactions are on different days"))
      case None =>
        val linkedCount =
          sql"""UPDATE budget.transactions SET recurring_transaction_id = ${recurringTransaction.id}, due_date = tx_date
                WHERE id = ANY($distinctTransactionIds)""".update.run()
        if (linkedCount == distinctTransactionIds.size) Right(())
        else
          throw IllegalStateException(
            s"Linked $linkedCount transactions instead of ${distinctTransactionIds.size}"
          )
    }
  }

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

  val layer: URLayer[UserDatabase, BudgetPlanRepository] = ZLayer.derive[BudgetPlanRepository]

}
