package moneystack.model.accounting

import java.time.Instant

import moneystack.model.Title

/**
  * A matching rule tags the transaction.
  *
  * @param priority
  *   the lower one runs first
  * @param accountId
  *   where `autoCategorize` posts the transaction
  * @param autoCategorize
  *   a matching rule also posts the transaction to `accountId`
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
