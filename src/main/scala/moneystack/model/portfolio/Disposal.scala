package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

/**
  * A FIFO disposal slice. Proceeds are net of the selling fee.
  */
final case class Disposal(
    activityId: ActivityId,
    accountId: InvestmentAccountId,
    assetId: AssetId,
    date: LocalDate,
    quantity: BigDecimal,
    proceeds: BigDecimal,
    cost: BigDecimal,
    currency: CurrencyCode,
    proceedsBase: BigDecimal,
    costBase: BigDecimal
) {

  def realized: BigDecimal     = proceeds - cost
  def realizedBase: BigDecimal = proceedsBase - costBase

}
