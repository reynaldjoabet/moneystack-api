package moneystack.http.response.budget

import moneystack.model.budget.*

/**
  * A transaction nobody has looked at yet, and what is worth checking about it.
  */
final case class ReviewItem(
    transaction: Transaction,
    missingCategory: Boolean,
    transfer: Option[TransferMatch]
)
