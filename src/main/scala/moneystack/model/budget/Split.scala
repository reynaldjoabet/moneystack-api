package moneystack.model.budget

import moneystack.model.FreeText

/**
  * One part of a transaction.
  *
  * @param tags
  *   cover only this part; the transaction's own tags cover all of them
  * @param refundOf
  *   in a split of income, makes the part the refund of that purchase, so one refund can cover
  *   several
  */
final case class Split(
    categoryId: CategoryId,
    amountMinor: Long,
    note: Option[FreeText],
    tags: List[TagId] = Nil,
    refundOf: Option[TransactionId] = None
) derives CanEqual
