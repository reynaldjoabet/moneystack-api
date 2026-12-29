package moneystack.model.portfolio

/**
  * Inputs in today's money. Returns are nominal and deflated by `inflation`; the FI number is
  * annual expenses over the safe withdrawal rate.
  */
final case class FireInput(
    currentPortfolio: BigDecimal,
    annualExpenses: BigDecimal,
    annualSavings: BigDecimal,
    expectedReturn: BigDecimal,
    returnVolatility: BigDecimal,
    inflation: BigDecimal,
    withdrawalRate: BigDecimal,
    currentAge: Int,
    retirementAge: Option[Int],
    horizonAge: Int,
    simulations: Int,
    seed: Long
)
