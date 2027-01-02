package moneystack.model.portfolio

/**
  * @param successRate
  *   share of simulations whose money lasts to the horizon when retiring at `retireAt`
  */
final case class FireResult(
    fireNumber: BigDecimal,
    realReturn: BigDecimal,
    fiAge: Option[Int],
    yearsToFi: Option[Int],
    retireAt: Int,
    projection: List[FireYear],
    successRate: BigDecimal,
    reachedFiRate: BigDecimal,
    percentiles: List[FirePercentiles]
)
