package moneystack.model.portfolio

import java.time.temporal.ChronoUnit
import java.time.LocalDate

import scala.math.BigDecimal.RoundingMode

/**
  * Declining-balance depreciation by vehicle class: year n loses the class's n-th rate (scaled by
  * the pace), 4% a year after the curve ends, and part years lose a pro-rata share.
  */
object Depreciation {

  val TailRatePct = 4

  def value(
      purchasePrice: BigDecimal,
      purchased: LocalDate,
      vehicleClass: VehicleClass,
      depreciationPace: DepreciationPace,
      on: LocalDate
  ): BigDecimal =
    if (!on.isAfter(purchased)) purchasePrice
    else {
      val days            = ChronoUnit.DAYS.between(purchased, on).toDouble
      val fullYears       = (days / 365.25).toInt
      val partial         = days / 365.25 - fullYears
      def rate(year: Int) =
        vehicleClass.curve
          .lift(year)
          .getOrElse(TailRatePct)
          .toDouble / 100 * depreciationPace.multiplier.toDouble
      val afterFull =
        (0 until fullYears).foldLeft(purchasePrice.toDouble)((v, y) => v * (1 - rate(y)).max(0))
      BigDecimal(afterFull * (1 - rate(fullYears) * partial).max(0))
        .setScale(2, RoundingMode.HALF_EVEN)
    }

  /**
    * The owner's share of an asset on `date`: the latest valuation, else a vehicle's depreciated
    * price, else the purchase price; nothing before purchase.
    */
  def assetValue(altAsset: AltAsset, valuations: List[AltValuation], date: LocalDate): BigDecimal =
    if (date.isBefore(altAsset.purchaseDate)) BigDecimal(0)
    else {
      val gross = valuations
        .filter(v => v.assetId == altAsset.id && !v.date.isAfter(date))
        .maxByOption(_.date)
        .map(_.value)
        .orElse(
          altAsset.vehicleClass.map(c =>
            value(
              altAsset.purchasePrice,
              altAsset.purchaseDate,
              c,
              altAsset.pace.getOrElse(DepreciationPace.Average),
              date
            )
          )
        )
        .getOrElse(altAsset.purchasePrice)
      gross * altAsset.ownershipBps.value / 10_000
    }

}
