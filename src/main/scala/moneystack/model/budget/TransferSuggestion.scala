package moneystack.model.budget

/**
  * An expense and an income that are likely one transfer; 100 is the best score.
  */
final case class TransferSuggestion(
    expense: TransferCandidate,
    income: TransferCandidate,
    score: Int
)
