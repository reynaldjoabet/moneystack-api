package moneystack.http.response.accounting

import moneystack.model.accounting.*

/**
  * `failed` lists auto-categorisations that a rule matched but posting rejected (e.g. a locked
  * period).
  */
final case class ImportResult(
    imported: Int,
    duplicates: Int,
    matched: Int,
    categorized: Int,
    failed: List[(BankTransactionId, String)]
)
