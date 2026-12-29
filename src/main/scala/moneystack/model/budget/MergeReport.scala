package moneystack.model.budget

/**
  * How many transactions changed, and how many transfers between two merged accounts are gone.
  */
final case class MergeReport(transactions: Int, deletedTransfers: Int)
