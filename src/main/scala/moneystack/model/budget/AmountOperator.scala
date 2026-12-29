package moneystack.model.budget

import moneystack.model.KeyedEnum

enum AmountOperator(val key: String) derives CanEqual {

  case Gte     extends AmountOperator("gte")
  case Lte     extends AmountOperator("lte")
  case Between extends AmountOperator("between")
  case Equals  extends AmountOperator("equals")

}

object AmountOperator extends KeyedEnum[AmountOperator] { def key(a: AmountOperator) = a.key }
