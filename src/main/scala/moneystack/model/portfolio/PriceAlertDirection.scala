package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum PriceAlertDirection(val key: String) derives CanEqual {

  case Above extends PriceAlertDirection("above")
  case Below extends PriceAlertDirection("below")

}

object PriceAlertDirection extends KeyedEnum[PriceAlertDirection] {
  def key(a: PriceAlertDirection) = a.key
}
