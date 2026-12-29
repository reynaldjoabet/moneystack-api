package moneystack.http.response.budget

/**
  * What a bulk change to transfers did, or with `applied` false would do; `skipped` counts the rest
  * by reason.
  */
final case class BulkTransfer(converted: Int, skipped: Map[String, Int], applied: Boolean)
