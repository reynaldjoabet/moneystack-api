package moneystack.model.accounting

import java.time.Instant

import moneystack.model.Title

/**
  * Lower `priority` runs first. A matching rule tags the transaction; with `autoCategorize` it also
  * posts it to `accountId`.
  */
final case class BankRule(
    id: BankRuleId,
    name: Title,
    priority: Int,
    applyTo: BankRuleApplyTo,
    conjunction: Conjunction,
    conditions: List[BankRuleCondition],
    accountId: LedgerAccountId,
    contactId: Option[ContactId],
    autoCategorize: Boolean,
    active: Boolean,
    createdAt: Instant
)
