package moneystack.model.budget

import moneystack.model.FreeText

/**
  * One part of a transaction. Its `tags` cover only this part; the transaction's own tags cover all
  * of them. In a split of income, `refundOf` makes the part the refund of that purchase, so one
  * refund can cover several.
  */
final case class Split(
    categoryId: CategoryId,
    amountMinor: Long,
    note: Option[FreeText],
    tags: List[TagId] = Nil,
    refundOf: Option[TransactionId] = None
) derives CanEqual
