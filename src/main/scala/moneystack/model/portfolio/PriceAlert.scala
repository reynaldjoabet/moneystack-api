package moneystack.model.portfolio

import java.time.Instant

/**
  * Tells the owner once when an asset closes at `price` or beyond it.
  *
  * @param price
  *   in the currency of the asset
  * @param triggeredAt
  *   when that happened. The alert is then over
  */
final case class PriceAlert(
    id: PriceAlertId,
    assetId: AssetId,
    direction: PriceAlertDirection,
    price: BigDecimal,
    createdAt: Instant,
    triggeredAt: Option[Instant]
)
