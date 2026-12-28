package moneystack.model.portfolio

import java.time.{Instant, LocalDate}

import moneystack.model.money.CurrencyCode
import moneystack.model.KeyedEnum
import resourceserver.model.jose.Subject

enum PriceAlertDirection(val key: String) derives CanEqual {

  case Above extends PriceAlertDirection("above")
  case Below extends PriceAlertDirection("below")

}

object PriceAlertDirection extends KeyedEnum[PriceAlertDirection] {
  def key(a: PriceAlertDirection) = a.key
}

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

/**
  * An alert that is over.
  *
  * @param close
  *   the price that was found on `date`
  */
final case class ReachedPrice(
    id: PriceAlertId,
    ownerId: Subject,
    symbol: Symbol,
    currency: CurrencyCode,
    direction: PriceAlertDirection,
    price: BigDecimal,
    date: LocalDate,
    close: BigDecimal
)
