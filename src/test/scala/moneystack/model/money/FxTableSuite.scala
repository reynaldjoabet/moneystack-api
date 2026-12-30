package moneystack.model.money

import java.time.LocalDate

import moneystack.model.Period
import munit.FunSuite

class FxTableSuite extends FunSuite {

  private val eur = CurrencyCode.EUR
  private val usd = CurrencyCode.USD
  private val gbp = CurrencyCode.GBP
  private val jpy = CurrencyCode("JPY")

  private def january(day: Int) = LocalDate.of(2026, 1, day)

  private def fxQuote(from: CurrencyCode, to: CurrencyCode, day: Int, rate: String) =
    FxQuote(from, to, january(day), BigDecimal(rate))

  // As the European Central Bank publishes them: only rates of the euro
  private val ofEuro = List(
    fxQuote(eur, usd, 1, "1.25"),
    fxQuote(eur, usd, 5, "1.6"),
    fxQuote(eur, gbp, 1, "0.5"),
    fxQuote(eur, gbp, 8, "0.8")
  )

  test("a pair converts directly and through its inverse") {
    val fxTable = FxTable(ofEuro)
    assertEquals(fxTable.rate(eur, usd, january(1)), Some(BigDecimal("1.25")))
    assertEquals(fxTable.rate(usd, eur, january(1)), Some(BigDecimal("0.8")))
  }

  test("a pair without a rate of its own converts through the euro, in both directions") {
    val fxTable = FxTable(ofEuro)
    assertEquals(fxTable.rate(usd, gbp, january(1)), Some(BigDecimal("0.4")))
    assertEquals(fxTable.rate(gbp, usd, january(1)), Some(BigDecimal("2.5")))
    // Each side has the latest rate of that day
    assertEquals(fxTable.rate(gbp, usd, january(6)), Some(BigDecimal("3.2")))
    assertEquals(fxTable.rate(gbp, usd, january(31)), Some(BigDecimal(2)))
  }

  test("the rates of the euro can also be stored the other way round") {
    val fxTable = FxTable(List(fxQuote(usd, eur, 1, "0.8"), fxQuote(gbp, eur, 1, "2")))
    assertEquals(fxTable.rate(gbp, usd, january(1)), Some(BigDecimal("2.5")))
  }

  test("a rate of the pair itself wins over the way through the euro") {
    val fxTable = FxTable(fxQuote(gbp, usd, 1, "2.6") :: ofEuro)
    assertEquals(fxTable.rate(gbp, usd, january(9)), Some(BigDecimal("2.6")))
    assertEquals(
      fxTable.steps(gbp, usd, january(1), january(31)).map((date, _) => date),
      List(january(1))
    )
  }

  test("there is no rate when one of the two sides is unknown") {
    val fxTable = FxTable(ofEuro)
    assertEquals(fxTable.rate(usd, jpy, january(1)), None)
    assertEquals(fxTable.rate(jpy, usd, january(1)), None)
    assertEquals(fxTable.rate(eur, jpy, january(1)), None)
    assertEquals(fxTable.steps(usd, jpy, january(1), january(31)), Nil)
  }

  test("through the euro, the rate changes when either side does") {
    assertEquals(
      FxTable(ofEuro).steps(gbp, usd, january(2), january(31)),
      List(
        january(2) -> BigDecimal("2.5"),
        january(5) -> BigDecimal("3.2"),
        january(8) -> BigDecimal(2)
      )
    )
  }

  test("a table with the rates of some days refuses any other day") {
    val fxTable = FxTable(ofEuro, Period(january(2), january(6)))
    assertEquals(fxTable.rate(eur, usd, january(2)), Some(BigDecimal("1.25")))
    assertEquals(fxTable.rate(eur, usd, january(6)), Some(BigDecimal("1.6")))
    val _ = intercept[IllegalStateException](fxTable.rate(eur, usd, january(1)))
    val _ = intercept[IllegalStateException](fxTable.rate(gbp, usd, january(7)))
    // Needs no rate
    assertEquals(fxTable.rate(usd, usd, january(7)), Some(BigDecimal(1)))
  }

}
