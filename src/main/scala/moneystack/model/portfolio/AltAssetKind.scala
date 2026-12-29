package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum AltAssetKind(val key: String) derives CanEqual {

  case RealEstate  extends AltAssetKind("real_estate")
  case Vehicle     extends AltAssetKind("vehicle")
  case Collectible extends AltAssetKind("collectible")
  case Business    extends AltAssetKind("business")
  case Other       extends AltAssetKind("other")

}

object AltAssetKind extends KeyedEnum[AltAssetKind] { def key(a: AltAssetKind) = a.key }
