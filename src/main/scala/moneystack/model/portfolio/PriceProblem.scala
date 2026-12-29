package moneystack.model.portfolio

import moneystack.model.KeyedEnum

/**
  * Why the last try to load the prices of an asset failed.
  */
enum PriceProblem(val key: String) derives CanEqual {

  case UnknownSymbol extends PriceProblem("unknown_symbol")

  /**
    * The provider has the asset in another currency than ours.
    */
  case OtherCurrency extends PriceProblem("other_currency")

  /**
    * The provider was down, refused, or sent something that we don't know.
    */
  case NoAnswer extends PriceProblem("no_answer")

}

object PriceProblem extends KeyedEnum[PriceProblem] { def key(a: PriceProblem) = a.key }
