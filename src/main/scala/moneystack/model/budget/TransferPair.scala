package moneystack.model.budget

/**
  * An expense and an income that are, or could be, one transfer between two accounts of the user.
  */
final case class TransferPair(expenseId: TransactionId, incomeId: TransactionId)
