package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.money.{CurrencyCode, FxTable}
import cats.syntax.all.*

/**
  * Which days of a report are added up together.
  */
enum EntryDays derives CanEqual {

  case Each

  /**
    * From each of these days until the next, in order. The sum is dated with the first of them. The
    * first must not be after the start of the report.
    */
  case From(starts: List[LocalDate])

}

/**
  * What the sums of a report are kept apart by, besides account, kind, category and the budgets
  * that don't count them. Without `tags` the entries have none.
  */
final case class EntryGroups(
    days: EntryDays,
    tags: Boolean = false,
    transactions: Boolean = false
)

/**
  * Entries added up by the database. `single` is the amount of each of them when they still have to
  * be converted, with the rate of `rateDay`.
  */
final case class EntrySum(
    transaction: Option[TransactionId],
    day: LocalDate,
    budgetAccountId: BudgetAccountId,
    kind: CategoryKind,
    categoryId: Option[CategoryId],
    excludedBudgets: List[BudgetId],
    tags: List[TagId],
    currency: CurrencyCode,
    rateDay: Option[LocalDate],
    single: Option[Long],
    sumMinor: Long,
    count: Long
) {

  def convertedTo(targetCurrency: CurrencyCode, fxTable: FxTable): Either[BudgetError, Entry] =
    EntrySum
      .converted(fxTable, currency, targetCurrency, rateDay, single, sumMinor, count)
      .map(Entry(day, budgetAccountId, kind, categoryId, _, excludedBudgets, tags))

}

object EntrySum {

  private[budget] def converted(
      fxTable: FxTable,
      fromCurrency: CurrencyCode,
      toCurrency: CurrencyCode,
      rateDay: Option[LocalDate],
      single: Option[Long],
      sumMinor: Long,
      count: Long
  ): Either[BudgetError, Long] =
    (rateDay, single)
      .mapN((day, amount) =>
        Reports.convert(fxTable, amount, fromCurrency, toCurrency, day).map(_ * count)
      )
      .getOrElse(Right(sumMinor))

}

/**
  * As [[EntrySum]], for what is linked to an objective.
  */
final case class ObjectiveSum(
    objectiveId: ObjectiveId,
    kind: TransactionKind,
    currency: CurrencyCode,
    rateDay: Option[LocalDate],
    single: Option[Long],
    sumMinor: Long,
    count: Long
) {

  def convertedTo(
      targetCurrency: CurrencyCode,
      fxTable: FxTable
  ): Either[BudgetError, (TransactionKind, Long)] =
    EntrySum
      .converted(fxTable, currency, targetCurrency, rateDay, single, sumMinor, count)
      .map(kind -> _)

}

final case class LargestExpense(
    id: TransactionId,
    currency: CurrencyCode,
    date: LocalDate,
    amountMinor: Long
)
