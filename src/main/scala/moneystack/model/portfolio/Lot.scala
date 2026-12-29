package moneystack.model.portfolio

import java.time.LocalDate

/**
  * An open tax lot; `costBase` is the cost in base currency at the acquisition-date rate.
  */
final case class Lot(
    activityId: ActivityId,
    acquiredOn: LocalDate,
    quantity: BigDecimal,
    cost: BigDecimal,
    costBase: BigDecimal
)
