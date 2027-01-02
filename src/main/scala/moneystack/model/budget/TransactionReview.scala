package moneystack.model.budget

/**
  * @param waiting
  *   counts everything that waits for review, also what `items` leaves out
  */
final case class TransactionReview(waiting: Int, items: List[TransactionReviewItem])
