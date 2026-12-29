package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum AssetKind(val key: String) derives CanEqual {

  case Equity    extends AssetKind("equity")
  case Etf       extends AssetKind("etf")
  case Fund      extends AssetKind("fund")
  case Bond      extends AssetKind("bond")
  case Crypto    extends AssetKind("crypto")
  case Commodity extends AssetKind("commodity")
  case Cash      extends AssetKind("cash")
  case Other     extends AssetKind("other")

}

object AssetKind extends KeyedEnum[AssetKind] { def key(a: AssetKind) = a.key }
