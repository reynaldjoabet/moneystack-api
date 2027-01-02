package moneystack.model.accounting

/**
  * @param failed
  *   auto-categorisations that a rule matched but posting rejected (e.g. a locked period)
  */
final case class BankTransactionImportReport(
    imported: Int,
    duplicates: Int,
    matched: Int,
    categorized: Int,
    failed: List[(BankTransactionId, String)]
)
