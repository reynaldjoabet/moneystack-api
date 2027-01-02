package moneystack.model.accounting

import moneystack.model.money.{AmountMinor, PriceMinor}

/**
  * @param baseMinor
  *   the allocation at the settlement rate
  * @param documentBaseMinor
  *   the allocation at the document's rate
  */
final case class Allocation(
    documentId: DocumentId,
    amountMinor: PriceMinor,
    baseMinor: AmountMinor,
    documentBaseMinor: AmountMinor
)
