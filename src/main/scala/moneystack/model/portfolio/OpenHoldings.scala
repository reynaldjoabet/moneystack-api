package moneystack.model.portfolio

import java.math.BigDecimal as JavaBigDecimal
import java.time.LocalDate

import moneystack.model.money.CurrencyCode

/**
  * What is open in several books together, by asset. A daily history keeps one and changes only the
  * assets that were traded, instead of going through all positions of all accounts on every day.
  */
final class OpenHoldings private (
    byCurrency: Map[CurrencyCode, Map[AssetId, HeldAsset]],
    exactCostBase: JavaBigDecimal
) {

  /**
    * What all of it cost, in base currency.
    */
  def costBase: BigDecimal = BigDecimal(exactCostBase)

  /**
    * After a change of these assets in `books`.
    */
  def updated(assetIds: List[AssetId], books: List[Book]): OpenHoldings =
    assetIds.foldLeft(this)((openHoldings, assetId) =>
      openHoldings.withPositions(assetId, books.flatMap(_.positions.get(assetId)))
    )

  // An asset has one currency, and so have all its positions (ActivityReplay.validate)
  private def withPositions(assetId: AssetId, positions: List[Position]): OpenHoldings =
    positions.headOption.fold(this) { position =>
      val heldAssets    = byCurrency.getOrElse(position.currency, Map.empty)
      val openPositions = positions.filter(_.quantity > 0)
      val costBefore    = heldAssets.get(assetId).fold(JavaBigDecimal.ZERO)(_.costBase)
      if (openPositions.isEmpty)
        new OpenHoldings(
          byCurrency.updated(position.currency, heldAssets.removed(assetId)),
          exactCostBase.subtract(costBefore)
        )
      else {
        val heldAsset = HeldAsset.of(openPositions)
        new OpenHoldings(
          byCurrency.updated(position.currency, heldAssets.updated(assetId, heldAsset)),
          exactCostBase.subtract(costBefore).add(heldAsset.costBase)
        )
      }
    }

  /**
    * What it is worth on `date`, in each currency.
    */
  def marketValues(
      replayContext: ReplayContext,
      date: LocalDate
  ): List[(CurrencyCode, BigDecimal)] =
    byCurrency.toList.map { (currency, heldAssets) =>
      val marketValue = heldAssets.foldLeft(JavaBigDecimal.ZERO) {
        case (sum, (assetId, heldAsset)) =>
          replayContext.prices.close(assetId, date) match {
            case Some(closingPrice) => sum.add(heldAsset.quantity.multiply(closingPrice.bigDecimal))
            // Each at the price of its own last trade
            case None =>
              heldAsset.positions.foldLeft(sum)((sumSoFar, position) =>
                sumSoFar.add(
                  position.quantity.bigDecimal.multiply(
                    Valuation.priceOf(position, replayContext, date).price.bigDecimal
                  )
                )
              )
          }
      }
      currency -> BigDecimal(marketValue)
    }

}

object OpenHoldings {

  val empty: OpenHoldings = new OpenHoldings(Map.empty, JavaBigDecimal.ZERO)

  def of(books: List[Book]): OpenHoldings =
    empty.updated(books.flatMap(_.positions.keys).distinct, books)

}
