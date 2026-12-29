package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.error.BudgetError
import moneystack.model.money.{CurrencyCode, FxTable}

/**
  * Entries of one line and one column, added up by the database as in [[EntrySum]]. A key is an id
  * or a month; there is none when the entry has no payee, for example.
  */
final case class PivotSum(
    lineKey: Option[String],
    columnKey: Option[String],
    currency: CurrencyCode,
    rateDay: Option[LocalDate],
    single: Option[Long],
    sumMinor: Long,
    count: Long
) {

  def convertedTo(
      targetCurrency: CurrencyCode,
      fxTable: FxTable
  ): Either[BudgetError, PivotAmount] =
    EntrySum
      .converted(fxTable, currency, targetCurrency, rateDay, single, sumMinor, count)
      .map(PivotAmount(lineKey, columnKey, _))

}
