package moneystack.model.budget

import moneystack.model.KeyedEnum

enum CategoryKind(val key: String) derives CanEqual {

  case Income  extends CategoryKind("income")
  case Expense extends CategoryKind("expense")

}

object CategoryKind extends KeyedEnum[CategoryKind] { def key(a: CategoryKind) = a.key }
