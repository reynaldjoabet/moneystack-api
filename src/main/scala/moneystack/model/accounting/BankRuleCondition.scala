package moneystack.model.accounting

/**
  * Description tests are case-insensitive; amount tests compare the absolute amount in minor units.
  */
final case class BankRuleCondition(field: BankRuleField, operator: BankRuleOperator, value: String)
