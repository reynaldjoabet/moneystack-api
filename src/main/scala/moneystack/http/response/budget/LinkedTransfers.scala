package moneystack.http.response.budget

/**
  * `skipped` counts the pairs that can't be one transfer, or no longer can.
  */
final case class LinkedTransfers(linked: Int, skipped: Int)
