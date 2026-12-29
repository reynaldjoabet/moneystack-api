package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode
import resourceserver.model.jose.Subject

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
