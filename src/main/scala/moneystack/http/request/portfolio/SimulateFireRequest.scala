package moneystack.http.request.portfolio

import moneystack.model.portfolio.*

/**
  * FIRE inputs with defaults: 7% return, 15% volatility, 2.5% inflation, 4% withdrawal, age 90,
  * 1000 runs.
  */
final case class SimulateFireRequest(
    currentPortfolio: BigDecimal,
    annualExpenses: BigDecimal,
    annualSavings: BigDecimal,
    currentAge: Int,
    expectedReturn: Option[BigDecimal],
    returnVolatility: Option[BigDecimal],
    inflation: Option[BigDecimal],
    withdrawalRate: Option[BigDecimal],
    retirementAge: Option[Int],
    horizonAge: Option[Int],
    simulations: Option[Int],
    seed: Option[Long]
) {

  def toFireInput: FireInput = FireInput(
    currentPortfolio,
    annualExpenses,
    annualSavings,
    expectedReturn.getOrElse(BigDecimal("0.07")),
    returnVolatility.getOrElse(BigDecimal("0.15")),
    inflation.getOrElse(BigDecimal("0.025")),
    withdrawalRate.getOrElse(BigDecimal("0.04")),
    currentAge,
    retirementAge,
    horizonAge.getOrElse(90),
    simulations.getOrElse(1000),
    seed.getOrElse(42L)
  )

}
