package moneystack.model.portfolio

import java.time.LocalDate
import java.util.UUID

import moneystack.model.money.{Bps, CurrencyCode}
import moneystack.model.text.{FreeText, Title}

/**
  * The request and response shapes of the net-worth routes.
  */
object NetWorthApi {

  final case class NewAltAsset(
      kind: AltAssetKind,
      name: Title,
      currency: CurrencyCode,
      purchasePrice: BigDecimal,
      purchaseDate: LocalDate,
      ownershipBps: Option[Bps],
      acquisitionCosts: Option[BigDecimal],
      vehicleClass: Option[VehicleClass],
      pace: Option[DepreciationPace],
      notes: Option[FreeText]
  )

  final case class NewLiability(
      kind: LiabilityKind,
      name: Title,
      currency: CurrencyCode,
      principal: BigDecimal,
      annualRate: BigDecimal,
      termMonths: Int,
      startDate: LocalDate,
      extraMonthlyPayment: Option[BigDecimal],
      securedBy: Option[AltAssetId],
      /**
        * `annuity` unless given.
        */
      repayment: Option[Repayment] = None
  )

  /**
    * A payment of `amount`; the parts left out are worked out (see `Amortization.splitPayment`).
    */
  final case class NewLoanPayment(
      date: LocalDate,
      amount: BigDecimal,
      principal: Option[BigDecimal],
      interest: Option[BigDecimal],
      fees: Option[BigDecimal]
  )

  final case class LoanSchedule(
      liability: Liability,
      monthlyPayment: BigDecimal,
      totalInterest: BigDecimal,
      payoffDate: Option[LocalDate],
      rows: List[LoanInstallment]
  )

  /**
    * What to leave out of the net worth. The loans that paid for it stay.
    */
  final case class NetWorthExclusions(altAssetKinds: Set[AltAssetKind], ventures: Boolean)

  object NetWorthExclusions {

    val none: NetWorthExclusions = NetWorthExclusions(Set.empty, ventures = false)

    /**
      * The kind of the line of a venture deal, next to those of [[AltAssetKind]].
      */
    val Venture: String = "venture"

    /**
      * One word of a request: `venture`, or a kind of other assets.
      */
    def parse(word: String): Either[String, NetWorthExclusions] =
      if (word == Venture) Right(none.copy(ventures = true))
      else
        AltAssetKind.parse(word).map(altAssetKind => none.copy(altAssetKinds = Set(altAssetKind)))

    def all(netWorthExclusions: List[NetWorthExclusions]): NetWorthExclusions =
      NetWorthExclusions(
        netWorthExclusions.flatMap(_.altAssetKinds).toSet,
        netWorthExclusions.exists(_.ventures)
      )

  }

  final case class NetWorthLine(id: UUID, name: Title, kind: String, value: BigDecimal)

  final case class NetWorth(
      asOf: LocalDate,
      currency: CurrencyCode,
      accounts: List[NetWorthLine],
      assets: List[NetWorthLine],
      liabilities: List[NetWorthLine],
      totalAssets: BigDecimal,
      totalLiabilities: BigDecimal,
      netWorth: BigDecimal
  )

  final case class NetWorthPoint(
      date: LocalDate,
      investments: BigDecimal,
      otherAssets: BigDecimal,
      liabilities: BigDecimal,
      netWorth: BigDecimal
  )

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
            Depreciation.value(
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
