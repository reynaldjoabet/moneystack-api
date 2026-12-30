package moneystack.model.portfolio

import java.time.LocalDate

/**
  * What the deals of a user are worth, and what came of them.
  */
object VentureReports {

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
    val dealOverview = overview(ventureDeal, ventureEvents, asOf)
    val after        = VenturePosition.afterEach(ventureDeal, ventureEvents)
    val before       = VenturePosition.opening(ventureDeal) :: after.map(_.position)
    VentureDetails(
      ventureDeal,
      dealOverview.status,
      dealOverview.metrics,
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
    if (
      cashFlows
        .filter((_, amount) => amount.signum != 0)
        .map((date, _) => date)
        .distinctBy(_.toEpochDay)
        .sizeIs < 2
    ) None
    else Performance.xirr(cashFlows).map(rounded(_, 6))
  }

}
