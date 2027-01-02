package moneystack.model.budget

/**
  * What a bulk change to transfers did, or would do.
  *
  * @param skipped
  *   counts the transactions that were not changed, by reason
  * @param applied
  *   false when it only shows what the change would do
  */
final case class BulkTransfer(converted: Int, skipped: Map[String, Int], applied: Boolean)
