package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum RebalanceMode(val key: String) derives CanEqual {

  /**
    * Only new cash is placed, into underweight categories in proportion to their shortfall.
    */
  case BuyOnly extends RebalanceMode("buy_only")

  /**
    * Buys and sells to land exactly on target.
    */
  case Full extends RebalanceMode("full")

}

object RebalanceMode extends KeyedEnum[RebalanceMode] { def key(a: RebalanceMode) = a.key }
