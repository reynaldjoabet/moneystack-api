package moneystack.model.budget

/**
  * Text tests are case-insensitive; amounts are minor units of the transaction's currency.
  */
enum RuleCondition derives CanEqual {

  case Text(field: TextField, op: TextOperator, values: List[String])
  case Payee(in: Boolean, ids: List[PayeeId])
  case Amount(op: AmountOperator, min: Option[Long], max: Option[Long])
  case Kind(kind: TransactionKind)
  case BudgetAccount(in: Boolean, ids: List[BudgetAccountId])
  case DayOfMonth(min: Int, max: Int)

}
