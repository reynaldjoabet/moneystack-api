package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.error.BudgetError
import moneystack.model.money.{CurrencyCode, FxTable}
import cats.syntax.all.*

/**
  * Entries added up by the database.
  *
  * @param rateDay
  *   the day whose rate converts `single`
  * @param single
  *   the amount of each entry, when they still have to be converted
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
