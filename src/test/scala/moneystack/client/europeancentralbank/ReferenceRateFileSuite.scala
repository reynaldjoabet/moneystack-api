package moneystack.client.europeancentralbank

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.time.LocalDate

import moneystack.model.money.{CurrencyCode, FxQuote}
import munit.FunSuite

class ReferenceRateFileSuite extends FunSuite {

  private def read(xml: String) = ReferenceRateFile.read(xml.getBytes(UTF_8))

  private def file(cubes: String, before: String = "") =
    s"""<?xml version="1.0" encoding="UTF-8"?>$before<gesmes:Envelope xmlns:gesmes="http://www.gesmes.org/xml/2002-08-01"
       |xmlns="http://www.ecb.int/vocabulary/2002-08-01/eurofxref"><gesmes:subject>Reference rates</gesmes:subject>
       |<Cube>$cubes</Cube></gesmes:Envelope>""".stripMargin

  private def day(cubes: String) = file(s"""<Cube time="2026-12-28">$cubes</Cube>""")

  private def fxQuote(to: String, date: String, rate: String) =
    FxQuote(CurrencyCode.EUR, CurrencyCode.assume(to), LocalDate.parse(date), BigDecimal(rate))

  test("reads every day and currency") {
    assertEquals(
      read(
        file(
          """<Cube time="2026-12-28"><Cube currency="USD" rate="1.0677"/><Cube currency="JPY" rate="173.58"/></Cube>
            |<Cube time="2026-12-23"><Cube currency="USD" rate="1"/></Cube>""".stripMargin
        )
      ),
      Right(
        List(
          fxQuote("USD", "2026-12-28", "1.0677"),
          fxQuote("JPY", "2026-12-28", "173.58"),
          fxQuote("USD", "2026-12-23", "1")
        )
      )
    )
  }

  test("reads single quotes, as in the file of one day") {
    assertEquals(
      read(file("<Cube time='2026-12-28'>\n\t<Cube currency='USD' rate='1.0677'/>\n</Cube>")),
      Right(List(fxQuote("USD", "2026-12-28", "1.0677")))
    )
  }

  test("refuses a rate that is not a number above zero, or that does not fit in the table") {
    List("0", "0.000", "-1", "", "N/A", "NaN", "1e9", "1,5", "1234567890", "1.12345678901").foreach(
      rate =>
        assertEquals(
          read(day(s"""<Cube currency="USD" rate="1.1"/><Cube currency="GBP" rate="$rate"/>""")),
          Left("A rate is not a number above zero"),
          rate
        )
    )
    assertEquals(
      read(day("""<Cube currency="USD"/>""")),
      Left("A rate is not a number above zero")
    )
  }

  test("refuses what is not a currency, and the euro itself") {
    List("usd", "US", "USDX", "", "EUR").foreach(currency =>
      assertEquals(
        read(day(s"""<Cube currency="$currency" rate="1.1"/>""")),
        Left("A currency is not a code of three letters, or is the euro"),
        currency
      )
    )
  }

  test("refuses a day that is not a date, and a rate without a day") {
    assertEquals(
      read(file("""<Cube time="2026-02-30"><Cube currency="USD" rate="1.1"/></Cube>""")),
      Left("A day is not a date")
    )
    assertEquals(
      read(file("""<Cube currency="USD" rate="1.1"/>""")),
      Left("A rate without a day")
    )
  }

  test("refuses two rates of one currency on one day") {
    assertEquals(
      read(day("""<Cube currency="USD" rate="1.1"/><Cube currency="USD" rate="1.2"/>""")),
      Left("Two rates of one currency on one day")
    )
  }

  test("refuses a file without rates, one that was cut off, and what is not XML") {
    val whole = day("""<Cube currency="USD" rate="1.1"/>""")
    assertEquals(read(file("")), Left("No rates"))
    assertEquals(read("<html><body>Maintenance</body></html>"), Left("No rates"))
    assertEquals(read(whole.dropRight(20)), Left("Not XML"))
    List("", "{}", "Service unavailable").foreach(text =>
      assertEquals(read(text), Left("Not XML"), text)
    )
  }

  test("does not read other files that the document names") {
    val secret = Files.createTempFile("secret", ".txt")
    try {
      val _    = Files.writeString(secret, "2026-12-28")
      val text = file(
        """<Cube time="2026-12-28">&secret;<Cube currency="USD" rate="1.1"/></Cube>""",
        s"""<!DOCTYPE a [<!ENTITY secret SYSTEM "${secret.toUri}">]>"""
      )
      assertEquals(read(text), Left("Not XML"))
    } finally Files.delete(secret)
  }

  test("does not expand texts that grow without end") {
    val entities = (1 to 30).map(n => s"""<!ENTITY a$n "${s"&a${n - 1};" * 10}">""").mkString
    val text     = file(
      """<Cube time="2026-12-28">&a30;<Cube currency="USD" rate="1.1"/></Cube>""",
      s"""<!DOCTYPE a [<!ENTITY a0 "x">$entities]>"""
    )
    assertEquals(read(text), Left("Not XML"))
  }

}
