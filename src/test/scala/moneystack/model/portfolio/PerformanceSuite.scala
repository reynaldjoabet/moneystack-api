package moneystack.model.portfolio

import java.time.LocalDate

import moneystack.model.money.CurrencyCode

class PerformanceSuite extends munit.FunSuite {

  private val d0 = LocalDate.of(2026, 1, 1)

  private def day(i: Int, total: Int, flow: Int = 0) =
    DailyValue(
      d0.plusDays(i.toLong),
      BigDecimal(total),
      BigDecimal(0),
      BigDecimal(total),
      BigDecimal(0),
      BigDecimal(0),
      BigDecimal(flow)
    )

  private def close(a: BigDecimal, b: Double, tolerance: Double = 1e-4) =
    assert(math.abs(a.toDouble - b) < tolerance, s"$a vs $b")

  test("an empty report and an opening balance have no daily returns") {
    val empty = Performance.report(CurrencyCode.USD, Nil)
    assertEquals(empty.returns, None)
    assertEquals(empty.curve, Nil)
    val opening = Performance.report(CurrencyCode.USD, List(day(0, 100)))
    assertEquals(opening.returns.map(_.twr), Some(BigDecimal(0)))
    assertEquals(opening.curve, List(ReturnPoint(d0, BigDecimal(100), BigDecimal(0))))
  }

  test("the chart and total compound unrounded returns across a deposit") {
    val series = List(day(0, 3), day(1, 4), day(2, 8, flow = 4), day(3, 12))
    val report = Performance.report(CurrencyCode.USD, series)
    assertEquals(
      report.curve.map(_.cumulativeTwr),
      List("0", "0.333333", "0.333333", "1").map(BigDecimal(_))
    )
    assertEquals(report.returns.map(_.twr), Some(BigDecimal(1)))
    assertEquals(report.curve.map(_.date), series.map(_.date))
  }

  test("time-weighted return ignores contributions") {
    // +10%, then a 100 deposit, then +10% on the new base
    val series   = List(day(0, 100), day(1, 110), day(2, 210, flow = 100), day(3, 231))
    val measured = Performance.measure(series).get
    close(measured.twr, 0.21)
    assertEquals(measured.netFlows, BigDecimal(100))
    assertEquals(measured.gain, BigDecimal(31))
    assertEquals(measured.twrAnnualized, None) // under 30 days
  }

  test("a deposit into an empty account is not a return") {
    val series = List(day(0, 0), day(1, 1000, flow = 1000), day(2, 1050))
    close(Performance.measure(series).get.twr, 0.05)
  }

  test("xirr of a 10% year") {
    val measured =
      Performance.xirr(List(d0 -> BigDecimal(-1000), d0.plusDays(365) -> BigDecimal(1100))).get
    close(measured, 0.10, 2e-3)
    assertEquals(Performance.xirr(List(d0 -> BigDecimal(5))), None)
  }

  test("money-weighted return weights the larger, later capital") {
    // small gain on 100, then a big loss after adding 1000: MWR is far below TWR
    val series = (0 to 60).toList.map { i =>
      if (i < 30) day(i, 100 + i)
      else if (i == 30) day(i, 1130, flow = 1000)
      else day(i, 1130 - (i - 30) * 5)
    }
    val measured = Performance.measure(series).get
    assert(
      measured.mwr.get < measured.twrAnnualized.get,
      s"mwr ${measured.mwr} twr ${measured.twrAnnualized}"
    )
  }

  test("max drawdown and annualisation") {
    assertEquals(
      Performance.maxDrawdown(List(1, 1.2, 0.9, 1.1).map(BigDecimal(_))),
      BigDecimal("-0.25")
    )
    close(Performance.annualize(BigDecimal("0.21"), 730).get, 0.1, 1e-3)
    assertEquals(Performance.annualize(BigDecimal("0.01"), 10), None)
  }

  test("investor cash flows: opening value and deposits out, closing value in") {
    val flows = Performance.cashFlows(List(day(0, 100), day(1, 210, flow = 100), day(2, 220)))
    assertEquals(
      flows.map((_, amount) => amount),
      List(BigDecimal(-100), BigDecimal(-100), BigDecimal(220))
    )
  }

  test("a yearly return that is too large for a number is left out") {
    // Four times 1 becomes 2 billion, and all but 1 is taken out again
    val high   = 2000000000
    val series = day(0, 1) :: (1 to 32).toList.map(i =>
      if (i > 8) day(i, 1) else if (i % 2 == 1) day(i, high) else day(i, 1, flow = 1 - high)
    )
    val measured = Performance.measure(series).get
    assertEquals(measured.twr, BigDecimal(high).pow(4) - 1)
    assertEquals(measured.twrAnnualized, None)
    assert(measured.volatility.isDefined)
    assertEquals(Performance.annualize(BigDecimal("1e30"), 30), None)
    assert(Performance.annualize(BigDecimal("1e30"), 3650).isDefined)
    assertEquals(Performance.annualize(BigDecimal("1e400"), 3650), None)
  }

  test("a volatility that is too large for a number is left out") {
    assertEquals(Performance.volatility(List(BigDecimal("1e200"), BigDecimal(0))), None)
    assertEquals(Performance.volatility(List(BigDecimal("1e400"), BigDecimal(0))), None)
    close(Performance.volatility(List(BigDecimal("0.01"), BigDecimal("-0.01"))).get, 0.2703, 1e-3)
  }

}
