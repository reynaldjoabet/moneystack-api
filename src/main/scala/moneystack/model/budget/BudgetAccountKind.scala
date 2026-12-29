package moneystack.model.budget

import moneystack.model.KeyedEnum

enum BudgetAccountKind(val key: String) derives CanEqual {

  case Cash       extends BudgetAccountKind("cash")
  case Checking   extends BudgetAccountKind("checking")
  case Savings    extends BudgetAccountKind("savings")
  case CreditCard extends BudgetAccountKind("credit_card")
  case Loan       extends BudgetAccountKind("loan")
  case Investment extends BudgetAccountKind("investment")
  case Other      extends BudgetAccountKind("other")

}

object BudgetAccountKind extends KeyedEnum[BudgetAccountKind] {
  def key(a: BudgetAccountKind) = a.key
}
