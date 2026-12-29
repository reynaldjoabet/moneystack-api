package moneystack.http.request.portfolio

import moneystack.model.portfolio.*

/**
  * @param price
  *   in the currency of the asset
  */
final case class NewPriceAlert(
    assetId: AssetId,
    direction: PriceAlertDirection,
    price: BigDecimal
)
