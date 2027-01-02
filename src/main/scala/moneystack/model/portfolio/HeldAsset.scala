package moneystack.model.portfolio

import java.math.BigDecimal as JavaBigDecimal

/**
  * The open positions of one asset in all accounts of a report, with their totals. The totals are
  * exact, and not rounded to the 34 digits of a Scala `BigDecimal`.
  *
  * @param quantity
  *   without the zeros at the end: a daily history multiplies with it for every day, and that is
  *   much faster with few digits
  */
final case class HeldAsset private (
    positions: List[Position],
    quantity: JavaBigDecimal,
    costBase: JavaBigDecimal
)

object HeldAsset {

  def of(positions: List[Position]): HeldAsset =
    HeldAsset(
      positions,
      sum(positions.map(_.quantity)).stripTrailingZeros.nn,
      sum(positions.map(_.costBase))
    )

  private def sum(amounts: List[BigDecimal]): JavaBigDecimal =
    amounts.foldLeft(JavaBigDecimal.ZERO)((total, amount) => total.add(amount.bigDecimal))

}
