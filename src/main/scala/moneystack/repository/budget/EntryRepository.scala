package moneystack.repository.budget

import java.time.LocalDate

import zio.*

import moneystack.model.budget.*
import moneystack.model.money.CurrencyCode
import moneystack.model.Period
import moneystack.repository.codecs.budget.given
import moneystack.repository.codecs.given
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * The income and spending behind the reports, added up by the database, so that a report costs the
  * server the groups it shows and not every transaction of the user. What counts as income or
  * spending is described at `Entry`.
  */
final class EntryRepository(database: UserDatabase) {

  import EntryRepository.*

  /**
    * The sums for each account and kind, and for what `by` asks. An amount that has to be converted
    * to `currency` is not added to others: each is converted and rounded by itself, as it always
    * was.
    */
  def sums(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      period: Period,
      currency: CurrencyCode,
      by: EntryGroups
  ): UIO[List[EntrySum]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else {
      val day = by.days match {
        case EntryDays.Each         => sql"e.tx_date"
        case EntryDays.From(starts) => sql"($starts)[width_bucket(e.tx_date, $starts)]"
      }
      // Fewer columns to sort by, which is much of the work
      val (category, excludedBudgets) =
        if (by.categories) (SqlLiteral("e.category_id"), SqlLiteral("e.excluded_budgets"))
        else (SqlLiteral("NULL::uuid"), SqlLiteral("'{}'::uuid[]"))
      val tags        = if (by.tags) SqlLiteral("e.tags") else SqlLiteral("'{}'::uuid[]")
      val transaction = if (by.transactions) SqlLiteral("e.id") else SqlLiteral("NULL::uuid")
      database.readAs(user)(
        sql"""SELECT transaction, day, account_id, kind, category_id, excluded_budgets, tags, currency,
                     rate_day, single, sum(amount)::int8, count(*)::int8
              FROM (SELECT $transaction AS transaction, $day AS day, e.account_id, e.kind,
                           $category AS category_id, $excludedBudgets AS excluded_budgets, $tags AS tags, e.currency, e.amount,
                           CASE WHEN e.currency <> $currency THEN e.tx_date END AS rate_day,
                           CASE WHEN e.currency <> $currency THEN e.amount END AS single
                    FROM (${entries(budgetAccountIds, period)}) AS e) AS grouped
              GROUP BY transaction, day, account_id, kind, category_id, excluded_budgets, tags, currency, rate_day, single
              ORDER BY day, account_id, kind, category_id, single"""
          .query[EntrySum]
          .run()
          .toList
      )
    }

  /**
    * The entries of `categoryKind` by what `line` and `column` ask for; without one of them they
    * are not kept apart by it. `None` when there are more sums than a table can have.
    */
  def pivotSums(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      period: Period,
      categoryKind: CategoryKind,
      currency: CurrencyCode,
      line: Option[PivotDimension],
      column: Option[PivotDimension]
  ): UIO[Option[List[PivotSum]]] =
    if (budgetAccountIds.isEmpty) ZIO.some(Nil)
    else {
      val tagged =
        if (List(line, column).flatten.contains(PivotDimension.Tag))
          SqlLiteral(
            "LEFT JOIN LATERAL (SELECT DISTINCT unnest(e.tags) AS tag_id) AS tagged ON true"
          )
        else SqlLiteral("")
      database
        .readAs(user)(
          sql"""SELECT line_key, column_key, currency, rate_day, single, sum(amount)::int8, count(*)::int8
                FROM (SELECT ${pivotKey(line)} AS line_key, ${pivotKey(
              column
            )} AS column_key, e.currency, e.amount,
                             CASE WHEN e.currency <> $currency THEN e.tx_date END AS rate_day,
                             CASE WHEN e.currency <> $currency THEN e.amount END AS single
                      FROM (${entries(budgetAccountIds, period)}) AS e
                      LEFT JOIN budget.categories c ON c.id = e.category_id $tagged
                      WHERE e.kind = $categoryKind) AS keyed
                GROUP BY line_key, column_key, currency, rate_day, single
                ORDER BY line_key, column_key, currency, rate_day, single LIMIT ${MaxPivotSums + 1}"""
            .query[PivotSum]
            .run()
            .toList
        )
        .map(pivotSums => Option.when(pivotSums.sizeIs <= MaxPivotSums)(pivotSums))
    }

  /**
    * How many transactions are behind the entries of each day.
    */
  def transactionCounts(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      period: Period
  ): UIO[Map[LocalDate, Int]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Map.empty)
    else
      database.readAs(user)(
        sql"""SELECT e.tx_date, count(DISTINCT e.id)::int4 FROM (${entries(
            budgetAccountIds,
            period
          )}) AS e
              GROUP BY e.tx_date""".query[(LocalDate, Int)].run().toMap
      )

  /**
    * The transaction with the most spending for each currency, and for each day too when it is not
    * `currency`: one of them is the largest after the conversion.
    */
  def largestExpenses(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      period: Period,
      currency: CurrencyCode
  ): UIO[List[LargestExpense]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(
        sql"""SELECT DISTINCT ON (currency, rate_day) id, currency, tx_date, amount
              FROM (SELECT e.id, e.currency, e.tx_date, sum(e.amount)::int8 AS amount,
                           CASE WHEN e.currency <> $currency THEN e.tx_date END AS rate_day
                    FROM (${entries(budgetAccountIds, period)}) AS e WHERE e.kind = 'expense'
                    GROUP BY e.id, e.currency, e.tx_date) AS expenses
              ORDER BY currency, rate_day, amount DESC, id""".query[LargestExpense].run().toList
      )

  /**
    * Tagged transfers out of `budgetAccountIds` as spending, in the form of [[sums]].
    */
  def taggedTransfers(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      period: Period,
      currency: CurrencyCode
  ): UIO[List[EntrySum]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(
        sql"""SELECT NULL::uuid, ${period.from}::date, account_id, 'expense', NULL::uuid, '{}'::uuid[], tags, currency,
                     rate_day, single, sum(amount_minor)::int8, count(*)::int8
              FROM (SELECT t.account_id, t.tags, a.currency, t.amount_minor,
                           CASE WHEN a.currency <> $currency THEN t.tx_date END AS rate_day,
                           CASE WHEN a.currency <> $currency THEN t.amount_minor END AS single
                    FROM budget.transactions t JOIN budget.accounts a ON a.id = t.account_id
                    WHERE t.account_id = ANY($budgetAccountIds) AND t.tx_date BETWEEN ${period.from} AND ${period.to}
                      AND t.kind = 'transfer' AND t.tags <> '{}' AND NOT t.exclude_from_stats) AS transfers
              GROUP BY account_id, tags, currency, rate_day, single
              ORDER BY account_id, currency, rate_day, single""".query[EntrySum].run().toList
      )

  /**
    * What was moved for each objective out of or into `budgetAccountIds`. An amount in another
    * currency than the objective's is not added to others, as in [[sums]].
    */
  def objectiveSums(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId]
  ): UIO[List[ObjectiveSum]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Nil)
    else
      database.readAs(user)(
        sql"""SELECT objective_id, kind, currency, rate_day, single, sum(amount_minor)::int8, count(*)::int8
              FROM (SELECT t.objective_id, t.kind, a.currency, t.amount_minor,
                           CASE WHEN a.currency <> o.currency THEN t.tx_date END AS rate_day,
                           CASE WHEN a.currency <> o.currency THEN t.amount_minor END AS single
                    FROM budget.transactions t
                    JOIN budget.accounts a ON a.id = t.account_id
                    JOIN budget.objectives o ON o.id = t.objective_id
                    WHERE t.account_id = ANY($budgetAccountIds)) AS moved
              GROUP BY objective_id, kind, currency, rate_day, single
              ORDER BY objective_id, kind, currency, rate_day, single"""
          .query[ObjectiveSum]
          .run()
          .toList
      )

  /**
    * The scheduled payments recorded in `period`, by recurring transaction and due date.
    */
  def paidOccurrences(
      user: Subject,
      budgetAccountIds: List[BudgetAccountId],
      period: Period
  ): UIO[Set[(RecurringTransactionId, LocalDate)]] =
    if (budgetAccountIds.isEmpty) ZIO.succeed(Set.empty)
    else
      database.readAs(user)(
        sql"""SELECT recurring_transaction_id, due_date FROM budget.transactions WHERE account_id = ANY($budgetAccountIds)
                AND tx_date BETWEEN ${period.from} AND ${period.to} AND recurring_transaction_id IS NOT NULL"""
          .query[(RecurringTransactionId, LocalDate)]
          .run()
          .toSet
      )

}

object EntryRepository {

  // An amount in another currency is a sum of its own, so there can be more than cells in the table
  private val MaxPivotSums = 100_000

  private def pivotKey(pivotDimension: Option[PivotDimension]): SqlLiteral =
    SqlLiteral(pivotDimension.fold("NULL::text") {
      case PivotDimension.Category       => "e.category_id::text"
      case PivotDimension.ParentCategory => "coalesce(c.parent_id, e.category_id)::text"
      case PivotDimension.Payee          => "e.payee_id::text"
      case PivotDimension.Tag            => "tagged.tag_id::text"
      case PivotDimension.BudgetAccount  => "e.account_id::text"
      case PivotDimension.Month          => "to_char(e.tx_date, 'YYYY-MM')"
    })

  /**
    * One row for each entry: a transaction, or each split of one. Income that gives a purchase back
    * is negative spending in the purchase's category. A purchase left out of the reports takes its
    * refunds with it. Only purchases in `budgetAccountIds` are looked at, which are those the user
    * sees.
    */
  private def entries(budgetAccountIds: List[BudgetAccountId], period: Period): Frag =
    sql"""SELECT t.id, t.tx_date, t.account_id, t.excluded_budgets, a.currency,
                 CASE WHEN t.refund_of IS NOT NULL OR s.refund_of IS NOT NULL THEN 'expense' ELSE t.kind END AS kind,
                 coalesce(s.category_id, t.category_id, purchase.category_id) AS category_id,
                 CASE WHEN t.refund_of IS NOT NULL OR s.refund_of IS NOT NULL THEN -1 ELSE 1 END
                   * coalesce(s.amount_minor, t.amount_minor) AS amount,
                 t.tags || coalesce(s.tags, '{}') AS tags,
                 coalesce(t.payee_id, purchase.payee_id, split_purchase.payee_id) AS payee_id
          FROM budget.transactions t
          JOIN budget.accounts a ON a.id = t.account_id
          LEFT JOIN budget.transactions purchase
            ON purchase.id = t.refund_of AND purchase.account_id = ANY($budgetAccountIds)
          LEFT JOIN budget.transaction_splits s ON s.transaction_id = t.id AND t.refund_of IS NULL
          LEFT JOIN budget.transactions split_purchase
            ON split_purchase.id = s.refund_of AND split_purchase.account_id = ANY($budgetAccountIds)
          WHERE t.account_id = ANY($budgetAccountIds) AND t.tx_date BETWEEN ${period.from} AND ${period.to}
            AND t.kind <> 'transfer' AND NOT t.exclude_from_stats
            AND purchase.exclude_from_stats IS NOT TRUE AND split_purchase.exclude_from_stats IS NOT TRUE"""

  val layer: URLayer[UserDatabase, EntryRepository] = ZLayer.derive[EntryRepository]

}
