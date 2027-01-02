package moneystack.model.budget

/**
  * An expense and an income that look like the two sides of one transfer.
  *
  * @param score
  *   0 to 100
  */
final case class TransferMatch(expense: Transaction, income: Transaction, score: Int)
    derives CanEqual
