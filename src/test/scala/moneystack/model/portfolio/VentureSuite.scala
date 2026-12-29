package moneystack.model.portfolio

import java.time.{Instant, LocalDate}
import java.util.UUID

import moneystack.model.money.{Bps, CurrencyCode}
import moneystack.model.portfolio.VentureEventKind.*
import moneystack.model.Title
import munit.FunSuite
import resourceserver.model.jose.Subject

class VentureSuite extends FunSuite {

  private val invested = LocalDate.of(2025, 1, 1)
  private val aYear    = invested.plusDays(365)
  private val twoYears = invested.plusDays(730)

  private def deal(carry: Bps = Bps(2_000), hurdle: Bps = Bps(0), entryFee: Int = 0) = VentureDeal(
    VentureDealId.assume(UUID.randomUUID()),
    Subject.assume("anna"),
    None,
    Title("Fund"),
    VentureStructure.SingleCompany,
    None,
    CurrencyCode.USD,
    BigDecimal(10_000),
    BigDecimal(entryFee),
    invested,
    None,
    Bps(200),
    carry,
    hurdle,
    None,
    Instant.EPOCH
  )

  private def event(
      kind: VentureEventKind,
      date: LocalDate,
      amount: Option[Int] = None,
      valueAfter: Option[Int] = None,
      manualCarry: Option[Int] = None,
      recorded: Int = 0
  ) = VentureEvent(
    VentureEventId.assume(UUID.randomUUID()),
    VentureDealId.assume(UUID.randomUUID()),
    kind,
    date,
    amount.map(BigDecimal(_)),
    valueAfter.map(BigDecimal(_)),
    manualCarry.map(BigDecimal(_)),
    None,
    Instant.ofEpochSecond(recorded.toLong)
  )

  private def paidOut(date: LocalDate, amount: Int) =
    event(Distribution, date, amount = Some(amount))

  private def exit(date: LocalDate, amount: Int, valueAfter: Int = 0) =
    event(Exit, date, amount = Some(amount), valueAfter = Some(valueAfter))

  private def valued(date: LocalDate, value: Int) = event(Valuation, date, valueAfter = Some(value))

  private def carries(ventureDeal: VentureDeal, ventureEvents: VentureEvent*) =
    VentureReports
      .details(ventureDeal, ventureEvents.toList, twoYears)
      .events
      .flatMap(_.carry)
      .map(_.toInt)

  private def current(ventureDeal: VentureDeal, ventureEvents: VentureEvent*) =
    VentureReports.overview(ventureDeal, ventureEvents.toList, twoYears)

  test("a new deal is worth what was paid for it, with the entry fee") {
    val overview = current(deal(entryFee = 500))
    assertEquals(overview.status, VentureStatus.Outstanding)
    assertEquals(overview.metrics.costBasis, BigDecimal(10_500))
    assertEquals(overview.metrics.currentValue, BigDecimal(10_500))
    assertEquals(overview.metrics.profit, BigDecimal(0))
    assertEquals(overview.metrics.tvpi, Some(BigDecimal(1)))
    assertEquals(overview.metrics.dpi, Some(BigDecimal(0)))
  }

  test("the manager takes a part only after all that was paid in came back") {
    val ventureDeal = deal(entryFee = 500)
    // 5,500 of the second payout are still the investor's own money: 20% of the other 14,500
    assertEquals(
      carries(ventureDeal, paidOut(aYear, 5_000), exit(twoYears, 20_000)),
      List(0, 2_900)
    )
    val overview = current(ventureDeal, paidOut(aYear, 5_000), exit(twoYears, 20_000))
    assertEquals(overview.status, VentureStatus.FullyExited)
    assertEquals(overview.metrics.distributions, BigDecimal(22_100))
    assertEquals(overview.metrics.carry, BigDecimal(2_900))
    assertEquals(overview.metrics.currentValue, BigDecimal(0))
    assertEquals(overview.metrics.profit, BigDecimal(11_600))
    assertEquals(overview.metrics.dpi, Some(BigDecimal("2.1048")))
  }

  test("the hurdle is a simple yearly return on what has not come back yet") {
    // 10% of 10,000 for a year belong to the investor first
    assertEquals(carries(deal(hurdle = Bps(1_000)), exit(aYear, 15_000)), List(800))
    // In the second year only on the 4,000 that are left: 1,000 + 400
    assertEquals(
      carries(deal(hurdle = Bps(1_000)), paidOut(aYear, 6_000), exit(twoYears, 10_400)),
      List(0, 1_000)
    )
    // No part of a profit that is below the hurdle
    assertEquals(carries(deal(hurdle = Bps(1_000)), exit(aYear, 10_900)), List(0))
  }

  test("an earlier event changes the carry of a later payout, but not one that was typed in") {
    val call = event(CapitalCall, invested.plusDays(10), amount = Some(2_000))
    assertEquals(carries(deal(), exit(aYear, 15_000)), List(1_000))
    assertEquals(carries(deal(), exit(aYear, 15_000), call), List(600))
    val typedIn = event(Distribution, aYear, amount = Some(15_000), manualCarry = Some(123))
    assertEquals(carries(deal(), typedIn, call), List(123))
    // What the investor got counts for the next one: 14,877 came back already
    assertEquals(carries(deal(), typedIn, paidOut(twoYears, 100)), List(123, 20))
  }

  test("calls and fees add to the cost, refunds lower it, and none of them has carry") {
    val details = VentureReports.details(
      deal(),
      List(
        event(CapitalCall, invested.plusDays(1), amount = Some(3_000)),
        event(Fee, invested.plusDays(2), amount = Some(100)),
        event(CapitalRefund, invested.plusDays(3), amount = Some(1_100))
      ),
      twoYears
    )
    assertEquals(details.metrics.costBasis, BigDecimal(12_000))
    assertEquals(details.metrics.currentValue, BigDecimal(12_000))
    assertEquals(details.status, VentureStatus.Outstanding)
    assertEquals(details.events.flatMap(_.carry), Nil)
    assertEquals(details.events.map(_.value.toInt), List(13_000, 13_100, 12_000))
  }

  test("money that moves after a valuation changes the value, a fee does not") {
    def value(ventureEvent: VentureEvent) =
      current(deal(), valued(aYear, 14_000), ventureEvent).metrics.currentValue.toInt
    val later = aYear.plusDays(1)
    assertEquals(value(event(CapitalCall, later, amount = Some(1_000))), 15_000)
    assertEquals(value(event(CapitalRefund, later, amount = Some(1_000))), 13_000)
    assertEquals(value(paidOut(later, 5_000)), 9_000)
    assertEquals(value(paidOut(later, 50_000)), 0)
    assertEquals(value(event(Fee, later, amount = Some(1_000))), 14_000)
    assertEquals(value(valued(later, 3_000)), 3_000)
  }

  test("the status follows from the events") {
    val writtenOff                           = event(Writedown, aYear, valueAfter = Some(0))
    def status(ventureEvents: VentureEvent*) = current(deal(), ventureEvents*).status
    assertEquals(
      status(event(Writedown, aYear, valueAfter = Some(1))),
      VentureStatus.Outstanding
    )
    assertEquals(status(writtenOff), VentureStatus.WrittenOff)
    assertEquals(status(paidOut(aYear, 1)), VentureStatus.PartialExit)
    assertEquals(status(exit(aYear, 1, valueAfter = 5)), VentureStatus.PartialExit)
    assertEquals(status(exit(aYear, 1)), VentureStatus.FullyExited)
    // Money that was held back for a while after the sale
    assertEquals(status(exit(aYear, 1), paidOut(twoYears, 5)), VentureStatus.FullyExited)
    // It was not worth nothing after all
    assertEquals(status(writtenOff, valued(twoYears, 5)), VentureStatus.Outstanding)
  }

  test("later events do not count yet, and nothing does before the investment") {
    val ventureEvents       = List(valued(aYear, 14_000), exit(twoYears, 20_000))
    def on(date: LocalDate) = VentureReports.overview(deal(), ventureEvents, date)
    assertEquals(on(invested.minusDays(1)).metrics.costBasis, BigDecimal(0))
    assertEquals(on(invested.minusDays(1)).metrics.tvpi, None)
    assertEquals(on(aYear.minusDays(1)).metrics.currentValue, BigDecimal(10_000))
    assertEquals(on(aYear).metrics.currentValue, BigDecimal(14_000))
    assertEquals(on(aYear).status, VentureStatus.Outstanding)
    assertEquals(on(twoYears).status, VentureStatus.FullyExited)
    // They are listed all the same
    assertEquals(VentureReports.details(deal(), ventureEvents, invested).events.size, 2)
  }

  test("events of one day count in the order in which they were recorded") {
    val first  = event(Valuation, aYear, valueAfter = Some(5), recorded = 1)
    val second = event(Valuation, aYear, valueAfter = Some(7), recorded = 2)
    assertEquals(current(deal(), second, first).metrics.currentValue, BigDecimal(7))
  }

  test("the yearly return counts what is left as if it were paid out on that day") {
    def irr(date: LocalDate, ventureEvents: VentureEvent*) =
      VentureReports
        .overview(deal(carry = Bps(0)), ventureEvents.toList, date)
        .metrics
        .irr
        .map(_.toDouble)
    val oneYear = irr(aYear, valued(aYear, 11_000)).getOrElse(fail("no return"))
    assertEqualsDouble(oneYear, 0.1, 0.0002)
    // Discounted with it, the payouts are what was paid in. Without carry, so that all of them are the investor's
    val twice = irr(twoYears, paidOut(aYear, 5_000), exit(twoYears, 6_050)).getOrElse(fail("none"))
    assertEqualsDouble(5_000 / (1 + twice) + 6_050 / math.pow(1 + twice, 2), 10_000, 5)
    assertEquals(irr(invested), None)
    assertEquals(irr(aYear, event(Writedown, aYear, valueAfter = Some(0))), None)
  }

  test("events that could not have happened are found") {
    def problem(ventureEvents: VentureEvent*) =
      VenturePosition.problem(deal(), ventureEvents.toList)
    val refund = event(CapitalRefund, aYear, amount = Some(12_000))
    assertEquals(problem(event(CapitalRefund, aYear, amount = Some(10_000))), None)
    assert(problem(refund).exists(_.contains("more than the 10000.00")))
    assertEquals(problem(refund, event(CapitalCall, invested, amount = Some(2_000))), None)
    assert(problem(refund, event(CapitalCall, twoYears, amount = Some(2_000))).nonEmpty)
    assert(problem(valued(invested.minusDays(1), 5)).nonEmpty)
    assertEquals(problem(valued(invested, 5)), None)
  }

}
