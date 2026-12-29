package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum LiabilityKind(val key: String) derives CanEqual {

  case Mortgage   extends LiabilityKind("mortgage")
  case Auto       extends LiabilityKind("auto")
  case Student    extends LiabilityKind("student")
  case Personal   extends LiabilityKind("personal")
  case Heloc      extends LiabilityKind("heloc")
  case Business   extends LiabilityKind("business")
  case Medical    extends LiabilityKind("medical")
  case CreditCard extends LiabilityKind("credit_card")
  case Other      extends LiabilityKind("other")

}

object LiabilityKind extends KeyedEnum[LiabilityKind] { def key(a: LiabilityKind) = a.key }
