package moneystack.model.accounting

import moneystack.model.money.{AmountMinor, Bps, PriceMinor, Quantity}
import moneystack.model.FreeText

/**
  * Amounts are in the document currency; `taxBps` snapshots the rate at issue.
  */
final case class DocumentLine(
    lineNo: Int,
    itemId: Option[ItemId],
    description: Option[FreeText],
    quantity: Quantity,
    unitPriceMinor: PriceMinor,
    accountId: LedgerAccountId,
    taxRateId: Option[TaxRateId],
    taxBps: Option[Bps],
    amountMinor: AmountMinor,
    taxMinor: AmountMinor
)
