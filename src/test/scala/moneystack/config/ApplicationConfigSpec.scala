package moneystack.config

import java.util.Base64

import zio.*
import zio.test.*

import moneystack.config.usage.UsageConfig
import moneystack.model.money.CurrencyCode
import moneystack.model.usage.StorageUnits
import resourceserver.config.SettingReader
import resourceserver.model.RequestLimit
import resourceserver.testkit.TestCredentials.serverKey

/**
  * Our own settings, and that they are checked together with those of the resource server. Its own
  * ones are tested in the library.
  */
object ApplicationConfigSpec extends ZIOSpecDefault {

  private val valid = Map(
    "PUBLIC_URL"         -> "https://api.example",
    "ISSUER"             -> "https://as.example",
    "AUDIENCE"           -> "https://api.example",
    "JWKS_URI"           -> "https://as.example/jwks",
    "INTROSPECTION_URI"  -> "https://as.example/introspect",
    "CLIENT_ID"          -> "api",
    "CLIENT_PRIVATE_KEY" -> serverKey.toJSONString,
    "DPOP_NONCE_KEY"     ->
      Base64.getEncoder.encodeToString(Array.tabulate(32)(n => (n * 7).toByte)),
    "DATABASE_HOST"     -> "db.internal",
    "DATABASE_NAME"     -> "api",
    "DATABASE_USER"     -> "api",
    "DATABASE_PASSWORD" -> "correct, horse"
  )

  private def load(settings: Map[String, String]) =
    ConfigProvider.fromMap(settings).load(ApplicationConfig.config)

  private def refused(settings: Map[String, String]) =
    load(settings).flip.map(SettingReader.problems(_).map((name, _) => name))

  def spec = suite("ApplicationConfig")(
    test("reads the currency of the books, with a default") {
      for {
        default <- load(valid)
        euro    <- load(valid + ("BASE_CURRENCY" -> "EUR"))
      } yield assertTrue(
        default.money.baseCurrency == CurrencyCode.USD,
        euro.money.baseCurrency == CurrencyCode("EUR"),
        euro.server.accessToken.issuer == "https://as.example"
      )
    },
    test("refuses a currency that is not one, and does not fall back to the default") {
      ZIO
        .foreach(List("", "eur", "EURO", "12"))(currency =>
          refused(valid + ("BASE_CURRENCY" -> currency))
        )
        .map(found => assertTrue(found.forall(_ == List("BASE_CURRENCY"))))
    },
    test("reads what users may take, with a default, and refuses what is no limit") {
      val names = List("MAX_REQUESTS_PER_USER", "MAX_STORED_PER_USER", "MAX_HEAVY_REQUESTS")
      for {
        default <- load(valid)
        found   <- load(valid ++ names.map(_ -> "7"))
        wrong   <- ZIO.foreach(List("", "x", "-1"))(value => refused(valid ++ names.map(_ -> value)))
      } yield assertTrue(
        default.usage == UsageConfig(RequestLimit(6), StorageUnits(25000L), RequestLimit(8)),
        found.usage == UsageConfig(RequestLimit(7), StorageUnits(7L), RequestLimit(7)),
        wrong.forall(_.toSet == names.toSet)
      )
    },
    test("reports mistakes in our settings and in those of the server at once") {
      refused(valid - "ISSUER" ++ Map("PORT" -> "x", "BASE_CURRENCY" -> "x")).map(found =>
        assertTrue(found.toSet == Set("ISSUER", "PORT", "BASE_CURRENCY"))
      )
    }
  )

}
