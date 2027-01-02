package moneystack.http.request.portfolio

import moneystack.model.portfolio.*

/**
  * @param price
  *   in the currency of the asset
  */
final case class CreatePriceAlertRequest(
    assetId: AssetId,
    direction: PriceAlertDirection,
    price: BigDecimal
) {

  def toNewPriceAlert: NewPriceAlert = NewPriceAlert(
    assetId = assetId,
    direction = direction,
    price = price
  )

}
