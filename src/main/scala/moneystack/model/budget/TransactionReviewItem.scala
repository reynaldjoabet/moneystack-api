package moneystack.model.budget

/**
  * A transaction nobody has looked at yet, and what is worth checking about it.
  */
final case class TransactionReviewItem(
    transaction: Transaction,
    missingCategory: Boolean,
    transfer: Option[TransferMatch]
)
