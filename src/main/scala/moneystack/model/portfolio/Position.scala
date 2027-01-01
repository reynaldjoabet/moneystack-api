package moneystack.model.portfolio

import scala.annotation.tailrec

import moneystack.model.money.CurrencyCode

/**
  * The open lots of one asset, oldest first, with their totals. The totals are kept up to date by
  * each change and not summed again: a daily history asks for them after every activity, and an
  * account can have tens of thousands of lots. Hence the private constructor.
  */
final case class Position private (
    assetId: AssetId,
    currency: CurrencyCode,
    lots: Vector[Lot],
    lastTradePrice: Option[BigDecimal],
    quantity: BigDecimal,
    cost: BigDecimal,
    costBase: BigDecimal,
    splits: Int
) {

  // For a daily history, which multiplies with it for every day: much faster without the zeros at the end
  private lazy val shortQuantity: BigDecimal = BigDecimal(quantity.bigDecimal.stripTrailingZeros)

  def valueAt(price: BigDecimal): BigDecimal = shortQuantity * price

  def averageCost: Option[BigDecimal] = Option.when(quantity > 0)(cost / quantity)

  def traded(price: BigDecimal): Position = copy(lastTradePrice = Some(price))

  def add(lot: Lot): Position =
    copy(
      lots = lots :+ lot,
      quantity = quantity + lot.quantity,
      cost = cost + lot.cost,
      costBase = costBase + lot.costBase
    )

  def split(ratio: BigDecimal): Position =
    Position
      .of(
        assetId,
        currency,
        lots.map(lot => lot.copy(quantity = lot.quantity * ratio)),
        lastTradePrice.map(_ / ratio)
      )
      .copy(splits = splits + 1)

  /**
    * Removes `wanted` from the oldest lots, and returns what is left and the slices taken. Looks
    * only at the lots it uses. The caller checks that there is enough.
    */
  def take(wanted: BigDecimal): (Position, Vector[Lot]) = {
    @tailrec
    def loop(
        restLots: Vector[Lot],
        taken: Vector[Lot],
        need: BigDecimal
    ): (Vector[Lot], Vector[Lot]) =
      restLots match {
        case lot +: laterLots if need > 0 =>
          if (lot.quantity <= need) loop(laterLots, taken :+ lot, need - lot.quantity)
          else {
            val share   = need / lot.quantity
            val usedLot =
              lot.copy(quantity = need, cost = lot.cost * share, costBase = lot.costBase * share)
            val keptLot = lot.copy(
              quantity = lot.quantity - need,
              cost = lot.cost - usedLot.cost,
              costBase = lot.costBase - usedLot.costBase
            )
            (keptLot +: laterLots, taken :+ usedLot)
          }
        case _ => (restLots, taken)
      }

    val (remainingLots, taken) = loop(lots, Vector.empty, wanted)
    val remaining              =
      // Nothing is left of the totals either, not even a rounding difference
      if (remainingLots.isEmpty)
        Position.empty(assetId, currency).copy(lastTradePrice = lastTradePrice)
      else
        copy(
          lots = remainingLots,
          quantity = quantity - taken.map(_.quantity).sum,
          cost = cost - taken.map(_.cost).sum,
          costBase = costBase - taken.map(_.costBase).sum
        )
    (remaining, taken)
  }

}

object Position {

  /**
    * Most splits of a position while it stays open. Each one changes every lot, so without a limit
    * thousands of splits of thousands of lots took 20 seconds of every report. Not a measured
    * limit: no real asset comes near it.
    */
  inline val MaxSplits = 100

  def empty(assetId: AssetId, currency: CurrencyCode): Position =
    of(assetId, currency, Vector.empty, None)

  def of(
      assetId: AssetId,
      currency: CurrencyCode,
      lots: Vector[Lot],
      lastTradePrice: Option[BigDecimal]
  ): Position =
    Position(
      assetId,
      currency,
      lots,
      lastTradePrice,
      lots.map(_.quantity).sum,
      lots.map(_.cost).sum,
      lots.map(_.costBase).sum,
      splits = 0
    )

}
