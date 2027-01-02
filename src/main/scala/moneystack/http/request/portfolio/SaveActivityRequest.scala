package moneystack.http.request.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.*
import moneystack.model.FreeText

/**
  * @param symbol
  *   may stand in for `assetId`; an unknown symbol is an error (create the asset first)
  */
final case class SaveActivityRequest(
    accountId: InvestmentAccountId,
    assetId: Option[AssetId],
    symbol: Option[Symbol],
    kind: ActivityType,
    date: LocalDate,
    quantity: Option[BigDecimal],
    unitPrice: Option[BigDecimal],
    amount: Option[BigDecimal],
    fee: Option[BigDecimal],
    currency: CurrencyCode,
    external: Option[Boolean],
    counterAccountId: Option[InvestmentAccountId],
    note: Option[FreeText]
) {

  def toActivityInput: ActivityInput = ActivityInput(
    accountId = accountId,
    assetId = assetId,
    symbol = symbol,
    kind = kind,
    date = date,
    quantity = quantity,
    unitPrice = unitPrice,
    amount = amount,
    fee = fee,
    currency = currency,
    external = external,
    counterAccountId = counterAccountId,
    note = note
  )

}
