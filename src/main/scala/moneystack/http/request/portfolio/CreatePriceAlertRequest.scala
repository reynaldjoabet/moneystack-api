package moneystack.http.request.portfolio

import moneystack.model.portfolio.*

final case class CreatePriceAlertRequest(
    assetId: AssetId,
    direction: PriceAlertDirection,
    price: BigDecimal
) {

  def newPriceAlert: NewPriceAlert = NewPriceAlert(
    assetId = assetId,
    direction = direction,
    price = price
  )

}
