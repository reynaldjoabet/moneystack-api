package moneystack.http.request.accounting

import moneystack.model.accounting.*
import moneystack.model.money.{PriceMinor, Quantity}
import moneystack.model.FreeText

/**
  * Item lines default their account and price from the item; free lines need both.
  */
final case class NewLine(
    itemId: Option[ItemId],
    description: Option[FreeText],
    quantity: Quantity,
    unitPriceMinor: Option[PriceMinor],
    accountId: Option[LedgerAccountId],
    taxRateId: Option[TaxRateId]
)
