package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum ActivityType(val key: String) derives CanEqual {

  case Buy         extends ActivityType("buy")
  case Sell        extends ActivityType("sell")
  case Dividend    extends ActivityType("dividend")
  case Interest    extends ActivityType("interest")
  case Deposit     extends ActivityType("deposit")
  case Withdrawal  extends ActivityType("withdrawal")
  case TransferIn  extends ActivityType("transfer_in")
  case TransferOut extends ActivityType("transfer_out")
  case Fee         extends ActivityType("fee")
  case Tax         extends ActivityType("tax")
  case Split       extends ActivityType("split")
  case Credit      extends ActivityType("credit")
  case Adjustment  extends ActivityType("adjustment")

  /**
    * Types that act on a position and so need an asset.
    */
  def needsAsset: Boolean = this match {
    case Buy | Sell | Split | Adjustment => true
    case _                               => false
  }

}

object ActivityType extends KeyedEnum[ActivityType] { def key(a: ActivityType) = a.key }
