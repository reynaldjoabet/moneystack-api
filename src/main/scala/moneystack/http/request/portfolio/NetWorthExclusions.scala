package moneystack.http.request.portfolio

import moneystack.model.portfolio.*

/**
  * What to leave out of the net worth. The loans that paid for it stay.
  */
final case class NetWorthExclusions(altAssetKinds: Set[AltAssetKind], ventures: Boolean)

object NetWorthExclusions {

  val none: NetWorthExclusions = NetWorthExclusions(Set.empty, ventures = false)

  /**
    * The kind of the line of a venture deal, next to those of [[AltAssetKind]].
    */
  val Venture: String = "venture"

  /**
    * One word of a request: `venture`, or a kind of other assets.
    */
  def parse(word: String): Either[String, NetWorthExclusions] =
    if (word == Venture) Right(none.copy(ventures = true))
    else
      AltAssetKind.parse(word).map(altAssetKind => none.copy(altAssetKinds = Set(altAssetKind)))

  def all(netWorthExclusions: List[NetWorthExclusions]): NetWorthExclusions =
    NetWorthExclusions(
      netWorthExclusions.flatMap(_.altAssetKinds).toSet,
      netWorthExclusions.exists(_.ventures)
    )

}
