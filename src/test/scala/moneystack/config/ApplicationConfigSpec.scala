package moneystack.config

import java.util.Base64

import zio.*
import zio.test.*

import moneystack.model.money.CurrencyCode
import moneystack.model.StorageUnits
import resourceserver.config.SettingReader
import resourceserver.model.{ClientId, ConcurrentRequestLimit}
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

  private val owner =
    Map("DATABASE_OWNER" -> "api_owner", "DATABASE_OWNER_PASSWORD" -> "battery")

  private def load(settings: Map[String, String]) =
    ConfigProvider.fromMap(settings).load(ApplicationConfig.config)

  private def refused(settings: Map[String, String]) =
    load(settings).flip.map(SettingReader.describeErrors(_).map((name, _) => name))

  def spec = suite("ApplicationConfig")(
    test("the API and standalone jobs require verified database TLS outside development") {
      val settings = valid + ("DATABASE_TLS" -> "disabled")
      val configs  = List(
        ApplicationConfig.config.map(_ => ()),
        JobDatabaseConfig.config.map(_ => ())
      )
      ZIO
        .foreach(configs) { config =>
          for {
            rejected <- ConfigProvider.fromMap(settings).load(config).flip
            _        <- ConfigProvider.fromMap(settings + ("ENVIRONMENT" -> "development")).load(config)
          } yield SettingReader.describeErrors(rejected).map((name, _) => name)
        }
        .map(errors => assertTrue(errors.forall(_ == List("DATABASE_TLS"))))
    },
    test("metrics default to loopback and per-client limits are opt-in") {
      for {
        local <- load(valid)
        pod   <-
          load(
            valid ++ Map("METRICS_HOST" -> "0.0.0.0", "MAX_CONCURRENT_REQUESTS_PER_CLIENT" -> "40")
          )
      } yield assertTrue(
        local.server.metrics.host.toString == "127.0.0.1",
        local.server.maxConcurrentRequestsPerClient.isEmpty,
        pod.server.metrics.host.toString == "0.0.0.0",
        pod.server.maxConcurrentRequestsPerClient.contains(ConcurrentRequestLimit(40))
      )
    },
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
        default           <- load(valid)
        applicationConfig <- load(valid ++ names.map(_ -> "7"))
        wrong             <- ZIO.foreach(List("", "x", "-1"))(value => refused(valid ++ names.map(_ -> value)))
      } yield assertTrue(
        default.usage == UsageConfig(
          ConcurrentRequestLimit(6),
          StorageUnits(25000L),
          ConcurrentRequestLimit(8)
        ),
        applicationConfig.usage == UsageConfig(
          ConcurrentRequestLimit(7),
          StorageUnits(7L),
          ConcurrentRequestLimit(7)
        ),
        wrong.forall(_.toSet == names.toSet)
      )
    },
    test("reads the owner of the tables in development, and needs none") {
      for {
        noApplicationConfig    <- load(valid)
        foundApplicationConfig <- load(valid ++ owner + ("ENVIRONMENT" -> "development"))
      } yield assertTrue(
        noApplicationConfig.migration.isEmpty,
        foundApplicationConfig.migration.map(_.owner).contains("api_owner"),
        foundApplicationConfig.migration.map(_.password.stringValue).contains("battery")
      )
    },
    test("refuses the owner of the tables in production, also when only half is there") {
      for {
        default    <- refused(valid ++ owner)
        production <- refused(valid ++ owner + ("ENVIRONMENT" -> "production"))
        halves     <- ZIO.foreach(owner.toList) { case setting @ (name, _) =>
                    refused(valid + setting).map(name -> _)
                  }
      } yield assertTrue(
        default.toSet == owner.keySet,
        production.toSet == owner.keySet,
        halves.forall((name, found) => found == List(name))
      )
    },
    test("refuses half of the owner's login in development, and an empty one") {
      val development = valid + ("ENVIRONMENT" -> "development")
      for {
        noPassword <- refused(development ++ owner - "DATABASE_OWNER_PASSWORD")
        noOwner    <- refused(development ++ owner - "DATABASE_OWNER")
        empty      <- refused(development ++ owner.map((name, _) => name -> ""))
      } yield assertTrue(
        noPassword == List("DATABASE_OWNER_PASSWORD"),
        noOwner == List("DATABASE_OWNER"),
        empty.toSet == owner.keySet
      )
    },
    test("reads where files go: nowhere, a folder or a bucket, and never half of a bucket") {
      val bucket = Map(
        "ATTACHMENTS_S3_ENDPOINT"          -> "https://s3.example.com",
        "ATTACHMENTS_S3_BUCKET"            -> "receipts",
        "ATTACHMENTS_S3_ACCESS_KEY_ID"     -> "AKID",
        "ATTACHMENTS_S3_SECRET_ACCESS_KEY" -> "hidden"
      )
      for {
        nowhere  <- load(valid)
        folder   <- load(valid + ("ATTACHMENTS_DIR" -> "/data"))
        inBucket <- load(valid ++ bucket)
        halves   <-
          ZIO.foreach(bucket.keys.toList)(name => refused(valid ++ bucket - name).map(name -> _))
        both     <- refused(valid ++ bucket + ("ATTACHMENTS_DIR" -> "/data"))
        relative <- refused(valid + ("ATTACHMENTS_DIR" -> "data"))
        wrong    <- ZIO.foreach(
                   List(
                     "ATTACHMENTS_S3_ENDPOINT" -> "http://s3.example.com",
                     "ATTACHMENTS_S3_ENDPOINT" -> "https://s3.example.com/",
                     "ATTACHMENTS_S3_BUCKET"   -> "../other",
                     "ATTACHMENTS_S3_REGION"   -> "a/b"
                   )
                 )((name, value) => refused(valid ++ bucket + (name -> value)).map(name -> _))
      } yield assertTrue(
        nowhere.attachments.isEmpty,
        folder.attachments.exists {
          case AttachmentConfig.InDirectory(directory) => directory.toString == "/data"
          case AttachmentConfig.InBucket(_)            => false
        },
        inBucket.attachments.exists {
          case AttachmentConfig.InDirectory(_)     => false
          case AttachmentConfig.InBucket(s3Config) => s3Config.bucket == "receipts"
        },
        !inBucket.toString.contains("hidden"),
        halves.forall((name, found) => found == List(name)),
        both == List("ATTACHMENTS_DIR"),
        relative == List("ATTACHMENTS_DIR"),
        wrong.forall((name, found) => found == List(name))
      )
    },
    test("reads the key for the tokens of banks, with optional previous key for rotation") {
      val key      = Base64.getEncoder.encodeToString(Array.tabulate(32)(n => (n * 5).toByte))
      val previous = Base64.getEncoder.encodeToString(Array.tabulate(32)(n => (n * 9).toByte))
      for {
        none     <- load(valid)
        some     <- load(valid + ("BANK_TOKENS_KEY" -> key))
        both     <- load(valid + ("BANK_TOKENS_KEY" -> key) + ("BANK_TOKENS_PREVIOUS_KEY" -> previous))
        onlyPrev <- refused(valid + ("BANK_TOKENS_PREVIOUS_KEY" -> previous))
        wrong    <- ZIO.foreach(List("", "x", "A" * 43 + "="))(value =>
                   refused(valid + ("BANK_TOKENS_KEY" -> value))
                 )
      } yield assertTrue(
        none.bankTokenKeys.isEmpty,
        some.bankTokenKeys.exists(_.previousKey.isEmpty),
        both.bankTokenKeys.exists(_.previousKey.isDefined),
        !both.toString.contains(key),
        !both.toString.contains(previous),
        onlyPrev == List("BANK_TOKENS_PREVIOUS_KEY"),
        wrong.forall(_ == List("BANK_TOKENS_KEY"))
      )
    },
    test("reads optional market-data client allowlist and refuses empty entries") {
      for {
        none  <- load(valid)
        many  <- load(valid + ("MARKET_DATA_CLIENT_IDS" -> " loader-a , loader-b "))
        wrong <- ZIO.foreach(List("", " ", "loader-a,", ",loader-b", "a,,b"))(value =>
                   refused(valid + ("MARKET_DATA_CLIENT_IDS" -> value))
                 )
      } yield assertTrue(
        none.marketDataClientIds.isEmpty,
        many.marketDataClientIds.contains(Set(ClientId("loader-a"), ClientId("loader-b"))),
        wrong.forall(_ == List("MARKET_DATA_CLIENT_IDS"))
      )
    },
    test("reports mistakes in our settings and in those of the server at once") {
      refused(valid - "ISSUER" ++ Map("PORT" -> "x", "BASE_CURRENCY" -> "x") ++ owner).map(found =>
        assertTrue(found.toSet == Set("ISSUER", "PORT", "BASE_CURRENCY") ++ owner.keySet)
      )
    }
  )

}
