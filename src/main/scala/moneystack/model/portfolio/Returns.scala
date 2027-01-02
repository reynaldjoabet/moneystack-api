package moneystack.model.portfolio

import java.time.LocalDate

/**
  * Returns over a valuation series. Rates are fractions (0.05 = 5%). Annualised figures need at
  * least 30 days.
  *
  * @param twr
  *   time-weighted, linking daily returns with flows at end of day, so contributions don't count as
  *   performance
  * @param mwr
  *   money-weighted (XIRR, annualised) from the investor's cash flows
  * @param volatility
  *   the annualised standard deviation of daily returns
  */
final case class Returns(
    from: LocalDate,
    to: LocalDate,
    startValue: BigDecimal,
    endValue: BigDecimal,
    netFlows: BigDecimal,
    gain: BigDecimal,
    twr: BigDecimal,
    twrAnnualized: Option[BigDecimal],
    mwr: Option[BigDecimal],
    volatility: Option[BigDecimal],
    maxDrawdown: BigDecimal
)
