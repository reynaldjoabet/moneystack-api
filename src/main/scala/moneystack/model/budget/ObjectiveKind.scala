package moneystack.model.budget

import moneystack.model.KeyedEnum

enum ObjectiveKind(val key: String) derives CanEqual {

  /**
    * Saving toward a target: linked expenses/transfers add, linked income withdraws.
    */
  case Goal extends ObjectiveKind("goal")

  /**
    * Money lent: linked expenses are lent out, linked income is repaid.
    */
  case Lent extends ObjectiveKind("lent")

  /**
    * Money borrowed: linked income is received, linked expenses repay it.
    */
  case Borrowed extends ObjectiveKind("borrowed")

}

object ObjectiveKind extends KeyedEnum[ObjectiveKind] { def key(a: ObjectiveKind) = a.key }
