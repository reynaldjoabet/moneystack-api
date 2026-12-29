package moneystack.repository.accounting

import java.time.Instant

import moneystack.model.accounting.*
import moneystack.model.Title
import moneystack.repository.codecs.accounting.given
import moneystack.repository.codecs.given
import com.augustnagro.magnum.DbCodec

/**
  * A bank rule as stored: its conditions are in `bank_rule_conditions`.
  */
private[repository] final case class BankRuleRow(
    id: BankRuleId,
    name: Title,
    priority: Int,
    applyTo: BankRuleApplyTo,
    conjunction: Conjunction,
    accountId: LedgerAccountId,
    contactId: Option[ContactId],
    autoCategorize: Boolean,
    active: Boolean,
    createdAt: Instant
) derives DbCodec {

  def toRule(bankRuleConditions: List[BankRuleCondition]): BankRule =
    BankRule(
      id,
      name,
      priority,
      applyTo,
      conjunction,
      bankRuleConditions,
      accountId,
      contactId,
      autoCategorize,
      active,
      createdAt
    )

}

private[repository] object BankRuleRow {

  def of(bankRule: BankRule): BankRuleRow =
    BankRuleRow(
      bankRule.id,
      bankRule.name,
      bankRule.priority,
      bankRule.applyTo,
      bankRule.conjunction,
      bankRule.accountId,
      bankRule.contactId,
      bankRule.autoCategorize,
      bankRule.active,
      bankRule.createdAt
    )

}
