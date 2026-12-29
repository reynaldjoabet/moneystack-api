package moneystack.model.portfolio

import moneystack.model.KeyedEnum

/**
  * Who publishes prices that we can load.
  */
enum PriceProvider(val key: String) derives CanEqual {

  /**
    * Shares, funds, bonds, metals, indexes and currencies of most exchanges.
    */
  case Yahoo extends PriceProvider("yahoo")

  /**
    * Crypto currencies.
    */
  case CoinGecko extends PriceProvider("coingecko")

}

object PriceProvider extends KeyedEnum[PriceProvider] { def key(a: PriceProvider) = a.key }
