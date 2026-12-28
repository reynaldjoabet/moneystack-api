package moneystack.model.accounting

import moneystack.model.text.Title

/**
  * The request and response shapes of bank feeds: rules, imported transactions and the import
  * report.
  */
object BankingApi {

  final case class NewBankRule(
      name: Title,
      priority: Option[Int],
      applyTo: BankRuleApplyTo,
      conjunction: Conjunction,
      conditions: List[BankRuleCondition],
      accountId: LedgerAccountId,
      contactId: Option[ContactId],
      autoCategorize: Boolean
  )

  final case class NewBankTransaction(
      date: java.time.LocalDate,
      description: Title,
      amountMinor: Long,
      externalId: Option[String]
  )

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

}
