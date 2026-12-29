package moneystack.model.portfolio

/**
  * In the currency of the deal.
  *
  * @param carry
  *   what the manager took
  * @param tvpi
  *   total value to paid-in: what is left and what came back, for each unit paid in
  * @param dpi
  *   distributed to paid-in: what came back, for each unit paid in
  * @param irr
  *   the yearly return as a fraction, as if the rest were paid out on that day. None until money
  *   went both ways on different days
  */
final case class VentureMetrics(
    costBasis: BigDecimal,
    currentValue: BigDecimal,
    distributions: BigDecimal,
    carry: BigDecimal,
    profit: BigDecimal,
    tvpi: Option[BigDecimal],
    dpi: Option[BigDecimal],
    irr: Option[BigDecimal]
)
