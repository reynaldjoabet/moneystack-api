package moneystack.client.yahoofinance

import java.nio.charset.StandardCharsets.UTF_8
import java.time.LocalDate

import munit.FunSuite
import moneystack.client.prices.PriceClient.Failure
import moneystack.model.money.CurrencyCode
import moneystack.model.portfolio.ClosePrice

class YahooChartSuite extends FunSuite {

  // 14:30 in New York is on the same day everywhere in these tests: 3, 7, 10 and 11 June 2024
  private val times = "[1717421400,1717767000,1718026200,1718112600]"

  private def chart(
      closes: String,
      currency: String = "\"USD\"",
      events: String = "",
      timestamps: String = times,
      zone: String = "America/New_York"
  ) =
    s"""{"chart":{"result":[{"meta":{"currency":$currency,"symbol":"X","exchangeTimezoneName":"$zone"},
       |"timestamp":$timestamps,$events"indicators":{"quote":[{"close":$closes}]}}],"error":null}}""".stripMargin

  private def split(second: Long, ratio: String) =
    s"""{"splits":{"$second":{"date":$second,$ratio,"splitRatio":"x"}}}"""

  private def read(document: String, currency: CurrencyCode = CurrencyCode.USD) =
    YahooChart.read(document.getBytes(UTF_8), currency)

  private def closes(document: String, currency: CurrencyCode = CurrencyCode.USD) =
    read(document, currency).map(_.map(_.close))

  private def day(dayOfMonth: Int) = LocalDate.of(2024, 6, dayOfMonth)

  test("reads a price for each day, without the noise of 32-bit numbers, and skips empty days") {
    assertEquals(
      read(chart("[342.010009765625,null,0.0123456789,750123.5]")),
      Right(
        List(
          ClosePrice(day(3), BigDecimal("342.0100")),
          ClosePrice(day(10), BigDecimal("0.01234568")),
          ClosePrice(day(11), BigDecimal("750123.5"))
        )
      )
    )
  }

  test("undoes the split for the days before it, and not on its own day") {
    // The real prices of Nvidia around its split of 10 for 1 on 10 June 2024
    val events = s""""events":${split(1718026200L, "\"numerator\":10.0,\"denominator\":1.0")},"""
    assertEquals(
      closes(
        chart("[115.0,120.88800048828125,121.79000091552734,120.91000366210938]", events = events)
      ),
      Right(List("1150", "1208.88", "121.79", "120.91").map(BigDecimal(_)))
    )
  }

  test("undoes a reverse split") {
    val events = s""""events":${split(1717767000L, "\"numerator\":1,\"denominator\":4")},"""
    assertEquals(closes(chart("[40,41,42,43]", events = events)).map(_.head), Right(BigDecimal(10)))
  }

  test("a split ratio can have a non-terminating decimal expansion") {
    val events = s""""events":${split(1717767000L, "\"numerator\":1,\"denominator\":3")},"""
    assertEquals(closes(chart("[1,2,3,4]", events = events)).map(_.head), Right(BigDecimal(1) / 3))
  }

  test("turns pence into pounds") {
    assertEquals(
      closes(chart("[127.05,1,1,1]", "\"GBp\""), CurrencyCode.GBP).map(_.head),
      Right(BigDecimal("1.2705"))
    )
  }

  test("counts the day in the time zone of the exchange") {
    // 23:30 in London on 3 June 2024 is 08:30 in Tokyo on the next day
    val found = read(
      chart("[1]", "\"JPY\"", timestamps = "[1717453800]", zone = "Asia/Tokyo"),
      CurrencyCode("JPY")
    )
    assertEquals(found.map(_.map(_.date)), Right(List(day(4))))
  }

  test("refuses another currency, also when there is none") {
    assertEquals(read(chart("[1,1,1,1]", "\"EUR\"")), Left(Failure.OtherCurrency))
    assertEquals(read(chart("[1,1,1,1]", "null")), Left(Failure.OtherCurrency))
  }

  test("an asset without a price in this period has none") {
    val document =
      """{"chart":{"result":[{"meta":{"currency":"USD","exchangeTimezoneName":"UTC"},"indicators":{"quote":[{}]}}],"error":null}}"""
    assertEquals(read(document), Right(Nil))
  }

  test("refuses what it does not know") {
    def malformed(document: String): Boolean = read(document) match {
      case Left(Failure.Malformed(_)) => true
      case _                          => false
    }
    List(
      "",
      "<html>",
      "{}",
      chart("[1,2]"),
      chart("[1,1,1,1]", zone = "Nowhere/Land"),
      chart("[1,1,1,1e999]"),
      chart(
        "[1,1,1,1]",
        events = s""""events":${split(1L, "\"numerator\":0,\"denominator\":1")},"""
      ),
      chart(
        "[1,1,1,1]",
        events = s""""events":${split(1L, "\"numerator\":1,\"denominator\":0")},"""
      )
    ).foreach(document => assert(malformed(document), document))
    assertEquals(read("""{"chart":{"result":null}}"""), Left(Failure.UnknownSymbol))
  }

  test("invalid UTF-8 in a skipped provider field is refused") {
    val bytes = chart("[1,2,3,4]").getBytes(UTF_8)
    bytes(bytes.indexOf('X'.toByte)) = 0xff.toByte
    assert(YahooChart.read(bytes, CurrencyCode.USD).isLeft)
  }

}
