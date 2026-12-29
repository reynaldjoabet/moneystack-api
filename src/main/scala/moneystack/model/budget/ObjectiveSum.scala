package moneystack.model.budget

import java.time.LocalDate

import moneystack.model.error.BudgetError
import moneystack.model.money.{CurrencyCode, FxTable}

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
