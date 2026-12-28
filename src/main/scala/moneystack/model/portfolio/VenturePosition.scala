package moneystack.model.portfolio

import java.time.temporal.ChronoUnit
import java.time.LocalDate

import moneystack.model.money.Bps
import moneystack.model.portfolio.PortfolioApi.money
import moneystack.model.portfolio.VentureEventKind.*

/**
  * Where a deal stands after some of its events.
  *
  * The manager takes a part of what is paid out only after the investor has got back all that was
  * paid in (`costBasis`), and on top the hurdle: a simple yearly return on what had not come back
  * yet. All payouts count together, and not each one alone.
  *
  * @param distributions
  *   what the investor got, without the manager's part
  * @param carry
  *   the manager's part, of all payouts
  * @param hurdle
  *   what the investor has earned until `date` before the manager takes a part
  * @param isValued
  *   whether an event has said what it is worth
  * @param closedAs
  *   why nothing is left of it
  */
final case class VenturePosition(
    date: LocalDate,
    costBasis: BigDecimal,
    distributions: BigDecimal,
    carry: BigDecimal,
    hurdle: BigDecimal,
    value: BigDecimal,
    isValued: Boolean,
    hasPaidOut: Boolean,
    closedAs: Option[VentureStatus]
) {

  def status: VentureStatus =
    closedAs.getOrElse(
      if (hasPaidOut) VentureStatus.PartialExit else VentureStatus.Outstanding
    )

  private def hurdleOn(day: LocalDate, hurdleBps: Bps): BigDecimal = {
    val notReturned = (costBasis - distributions).max(0)
    val days        = ChronoUnit.DAYS.between(date, day)
    hurdle + notReturned * hurdleBps.value * days / (10_000 * VenturePosition.DaysPerYear)
  }

  /**
    * The manager's part of a payout of `amount`.
    */
  private def carryOf(amount: BigDecimal, earned: BigDecimal, carryBps: Bps): BigDecimal = {
    val firstToInvestor = (costBasis + earned - distributions).max(0)
    money((amount - firstToInvestor).max(0) * carryBps.value / 10_000).min(amount)
  }

  private def after(ventureDeal: VentureDeal, ventureEvent: VentureEvent): VenturePosition = {
    val amount  = ventureEvent.amount.getOrElse(BigDecimal(0))
    val earned  = hurdleOn(ventureEvent.date, ventureDeal.hurdleBps)
    val updated = copy(date = ventureEvent.date, hurdle = earned)
    val moved   = ventureEvent.kind match {
      case CapitalCall =>
        updated.copy(costBasis = costBasis + amount, value = value + amount, closedAs = None)
      case CapitalRefund =>
        updated.copy(
          costBasis = (costBasis - amount).max(0),
          value = (value - amount).max(0)
        )
      case Fee =>
        // Without a valuation a deal is worth what it cost. A valuation doesn't change with a fee
        updated.copy(
          costBasis = costBasis + amount,
          value = if (isValued || closedAs.isDefined) value else value + amount
        )
      case Distribution | Exit =>
        val carryPart =
          ventureEvent.manualCarry.getOrElse(carryOf(amount, earned, ventureDeal.carryBps))
        updated.copy(
          distributions = distributions + amount - carryPart,
          carry = carry + carryPart,
          value = (value - amount).max(0),
          hasPaidOut = true
        )
      case Valuation | Writedown => updated
    }
    ventureEvent.valueAfter.fold(moved)(valueAfter =>
      moved.copy(
        value = valueAfter,
        isValued = true,
        closedAs = ventureEvent.kind match {
          case Exit if valueAfter == 0      => Some(VentureStatus.FullyExited)
          case Writedown if valueAfter == 0 => Some(VentureStatus.WrittenOff)
          case _                            => None
        }
      )
    )
  }

}

object VenturePosition {

  private val DaysPerYear = 365

  /**
    * An event with where the deal stands after it.
    */
  type AfterEvent = (event: VentureEvent, position: VenturePosition)

  /**
    * After the first payment. It is worth what it cost, until an event says something else.
    */
  def opening(ventureDeal: VentureDeal): VenturePosition = {
    val paid = ventureDeal.principal + ventureDeal.entryFee
    VenturePosition(
      ventureDeal.investmentDate,
      costBasis = paid,
      distributions = BigDecimal(0),
      carry = BigDecimal(0),
      hurdle = BigDecimal(0),
      value = paid,
      isValued = false,
      hasPaidOut = false,
      closedAs = None
    )
  }

  /**
    * After each event, oldest first. Those of one day are in the order in which they were recorded.
    */
  def afterEach(ventureDeal: VentureDeal, ventureEvents: List[VentureEvent]): List[AfterEvent] = {
    val sorted = ventureEvents.sortBy(ventureEvent =>
      (ventureEvent.date.toEpochDay, ventureEvent.createdAt, ventureEvent.id.value)
    )
    sorted.zip(sorted.scanLeft(opening(ventureDeal))(_.after(ventureDeal, _)).drop(1))
  }

  /**
    * What cannot be true of these events together.
    */
  def problem(ventureDeal: VentureDeal, ventureEvents: List[VentureEvent]): Option[String] = {
    val after  = afterEach(ventureDeal, ventureEvents)
    val before = opening(ventureDeal) :: after.map(_.position)
    if (ventureEvents.exists(_.date.isBefore(ventureDeal.investmentDate)))
      Some("an event is before the investment")
    else
      after.zip(before).collectFirst {
        case (step, previousPosition)
            if step.event.kind == CapitalRefund &&
              step.event.amount.exists(_ > previousPosition.costBasis) =>
          s"the refund on ${step.event.date} is more than the ${money(previousPosition.costBasis)} that was paid in"
      }
  }

}
