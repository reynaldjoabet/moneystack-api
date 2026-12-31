package moneystack.config

import java.time.LocalDate

import zio.*
import zio.test.*

import resourceserver.config.SettingReader
import resourceserver.model.database.DatabaseTls

object ReferenceRateConfigSpec extends ZIOSpecDefault {

  private val valid = Map(
    "DATABASE_HOST"     -> "db.internal",
    "DATABASE_NAME"     -> "api",
    "DATABASE_USER"     -> "api_rates",
    "DATABASE_PASSWORD" -> "correct, horse"
  )

  private def load(settings: Map[String, String]) =
    ConfigProvider.fromMap(settings).load(ReferenceRateConfig.config)

  private def refused(settings: Map[String, String]) =
    load(settings).flip.map(SettingReader.describeErrors)

  def spec = suite("ReferenceRateConfig")(
    test("reads the first day, which can be left out, and checks the certificate of the database") {
      for {
        recent <- load(valid)
        since  <- load(valid + ("RATES_SINCE" -> "2020-01-31"))
      } yield assertTrue(
        recent.since.isEmpty,
        since.since.contains(LocalDate.of(2020, 1, 31)),
        recent.database.tls == DatabaseTls.Verified,
        !recent.toString.contains("horse")
      )
    },
    test("refuses a mistyped day, and reports it together with what is missing") {
      for {
        mistyped <- refused(valid + ("RATES_SINCE" -> "31.01.2020"))
        empty    <- refused(valid + ("RATES_SINCE" -> ""))
        both     <- refused(valid - "DATABASE_PASSWORD" + ("RATES_SINCE" -> "2020-02-30"))
      } yield assertTrue(
        mistyped == List("RATES_SINCE" -> "Should be a date such as 2020-01-31"),
        empty.map((settingName, _) => settingName) == List("RATES_SINCE"),
        both.map((settingName, _) => settingName) == List("DATABASE_PASSWORD", "RATES_SINCE")
      )
    }
  )

}
