package moneystack.model.portfolio

/**
  * `trade` is what to buy (positive) or sell (negative) to reach the target.
  */
final case class RebalanceTrade(
    category: String,
    current: BigDecimal,
    target: BigDecimal,
    trade: BigDecimal
)
