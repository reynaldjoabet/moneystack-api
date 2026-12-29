package moneystack.model.budget

import moneystack.model.KeyedEnum

/**
  * Who set a transaction's category, so rules never overwrite a person's choice.
  */
enum CategorySource(val key: String) derives CanEqual {

  case Manual    extends CategorySource("manual")
  case Payee     extends CategorySource("payee")
  case Rule      extends CategorySource("rule")
  case Recurring extends CategorySource("recurring")
  case Unset     extends CategorySource("unset")

}

object CategorySource extends KeyedEnum[CategorySource] { def key(a: CategorySource) = a.key }
