package moneystack.model.accounting

import moneystack.model.money.{AmountMinor, PriceMinor}

/**
  * `baseMinor` is the allocation at the settlement rate, `documentBaseMinor` at the document's.
  */
final case class Allocation(
    documentId: DocumentId,
    amountMinor: PriceMinor,
    baseMinor: AmountMinor,
    documentBaseMinor: AmountMinor
)
