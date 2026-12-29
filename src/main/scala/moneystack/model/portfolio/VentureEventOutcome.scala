package moneystack.model.portfolio

/**
  * @param carry
  *   the manager's part. Only for a payout, like `received`
  * @param received
  *   what the investor got of it
  * @param value
  *   what the deal is worth afterwards
  */
final case class VentureEventOutcome(
    event: VentureEvent,
    carry: Option[BigDecimal],
    received: Option[BigDecimal],
    value: BigDecimal
)
