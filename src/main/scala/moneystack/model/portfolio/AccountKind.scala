package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum AccountKind(val key: String) derives CanEqual {

  case Brokerage     extends AccountKind("brokerage")
  case Retirement    extends AccountKind("retirement")
  case TaxAdvantaged extends AccountKind("tax_advantaged") // PEA, ISA, TFSA, ...
  case Crypto        extends AccountKind("crypto")
  case Savings       extends AccountKind("savings")
  case Cash          extends AccountKind("cash")
  case Other         extends AccountKind("other")

}

object AccountKind extends KeyedEnum[AccountKind] { def key(a: AccountKind) = a.key }
