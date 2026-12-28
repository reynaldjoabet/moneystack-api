package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.{Bps, CurrencyCode}
import moneystack.model.portfolio.PortfolioApi.money
import moneystack.model.text.{FreeText, Title}

/**
  * The request and response shapes of the venture routes.
  */
object VentureApi {

  /**
    * A fee that is left out is 0.
    */
  final case class NewVenturePlatform(
      name: Title,
      entryFeeBps: Option[Bps],
      managementFeeBps: Option[Bps],
      carryBps: Option[Bps],
      hurdleBps: Option[Bps],
      notes: Option[FreeText]
  )

  /**
    * What is left out of the fees comes from the platform, and is 0 without one.
    *
    * @param entryFee
    *   as an amount, which wins over `entryFeeBps`
    */
  final case class NewVentureDeal(
      platformId: Option[VenturePlatformId],
      name: Title,
      structure: VentureStructure,
      targetCompany: Option[Title],
      currency: CurrencyCode,
      principal: BigDecimal,
      entryFee: Option[BigDecimal],
      entryFeeBps: Option[Bps],
      investmentDate: LocalDate,
      expectedExit: Option[LocalDate],
      managementFeeBps: Option[Bps],
      carryBps: Option[Bps],
      hurdleBps: Option[Bps],
      notes: Option[FreeText]
  )

  final case class NewVentureEvent(
      kind: VentureEventKind,
      date: LocalDate,
      amount: Option[BigDecimal],
      valueAfter: Option[BigDecimal],
      manualCarry: Option[BigDecimal],
      notes: Option[FreeText]
  )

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

  final case class VentureOverview(
      deal: VentureDeal,
      status: VentureStatus,
      metrics: VentureMetrics
  )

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

  /**
    * @param events
    *   oldest first, also those after the day of the metrics
    */
  final case class VentureDetails(
      deal: VentureDeal,
      status: VentureStatus,
      metrics: VentureMetrics,
      events: List[VentureEventOutcome]
  )

  /**
    * As of `asOf`: later events don't count yet, and before the investment everything is 0.
    */
  def overview(
      ventureDeal: VentureDeal,
      ventureEvents: List[VentureEvent],
      asOf: LocalDate
  ): VentureOverview =
    if (asOf.isBefore(ventureDeal.investmentDate)) {
      val zero = BigDecimal(0)
      VentureOverview(
        ventureDeal,
        VentureStatus.Outstanding,
        VentureMetrics(zero, zero, zero, zero, zero, None, None, None)
      )
    } else {
      val after =
        VenturePosition.afterEach(ventureDeal, ventureEvents.filter(!_.date.isAfter(asOf)))
      val position = after.lastOption.fold(VenturePosition.opening(ventureDeal))(_.position)
      val returned = position.value + position.distributions
      VentureOverview(
        ventureDeal,
        position.status,
        VentureMetrics(
          money(position.costBasis),
          money(position.value),
          money(position.distributions),
          money(position.carry),
          money(returned - position.costBasis),
          ratio(returned, position.costBasis),
          ratio(position.distributions, position.costBasis),
          irr(ventureDeal, after, position, asOf)
        )
      )
    }

  def details(
      ventureDeal: VentureDeal,
      ventureEvents: List[VentureEvent],
      asOf: LocalDate
  ): VentureDetails = {
    val current = overview(ventureDeal, ventureEvents, asOf)
    val after   = VenturePosition.afterEach(ventureDeal, ventureEvents)
    val before  = VenturePosition.opening(ventureDeal) :: after.map(_.position)
    VentureDetails(
      ventureDeal,
      current.status,
      current.metrics,
      after.zip(before).map { (step, previousPosition) =>
        def ofPayout(amount: BigDecimal) = Option.when(step.event.kind.hasCarry)(money(amount))
        VentureEventOutcome(
          step.event,
          ofPayout(step.position.carry - previousPosition.carry),
          ofPayout(step.position.distributions - previousPosition.distributions),
          money(step.position.value)
        )
      }
    )
  }

  private def ratio(amount: BigDecimal, costBasis: BigDecimal): Option[BigDecimal] =
    Option.when(costBasis > 0)(rounded(amount / costBasis, 4))

  private def rounded(number: BigDecimal, decimals: Int): BigDecimal =
    number.setScale(decimals, BigDecimal.RoundingMode.HALF_EVEN)

  private def irr(
      ventureDeal: VentureDeal,
      after: List[VenturePosition.AfterEvent],
      position: VenturePosition,
      asOf: LocalDate
  ): Option[BigDecimal] = {
    val opening   = VenturePosition.opening(ventureDeal)
    val movements = after.zip(opening :: after.map(_.position)).map { (step, previousPosition) =>
      val paidIn  = step.position.costBasis - previousPosition.costBasis
      val paidOut = step.position.distributions - previousPosition.distributions
      step.event.date -> (paidOut - paidIn)
    }
    val cashFlows = (ventureDeal.investmentDate -> -opening.costBasis) ::
      movements ::: List(asOf -> position.value)
    // On one day there is no yearly return, and the calculation would answer its first guess
    if (cashFlows.filter(_._2.signum != 0).map(_._1).distinctBy(_.toEpochDay).sizeIs < 2) None
    else Performance.xirr(cashFlows).map(rounded(_, 6))
  }

}
