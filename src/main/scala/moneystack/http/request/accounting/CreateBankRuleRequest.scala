package moneystack.http.request.accounting

import moneystack.model.accounting.*
import moneystack.model.Title

final case class CreateBankRuleRequest(
    name: Title,
    priority: Option[Int],
    applyTo: BankRuleApplyTo,
    conjunction: Conjunction,
    conditions: List[BankRuleCondition],
    accountId: LedgerAccountId,
    contactId: Option[ContactId],
    autoCategorize: Boolean
) {

  def toNewBankRule: NewBankRule = NewBankRule(
    name = name,
    priority = priority,
    applyTo = applyTo,
    conjunction = conjunction,
    conditions = conditions,
    accountId = accountId,
    contactId = contactId,
    autoCategorize = autoCategorize
  )

}
