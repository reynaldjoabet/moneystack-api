package moneystack.config

import java.util.Base64

import zio.*
import zio.test.*

import resourceserver.config.SettingReader

object BankSyncConfigSpec extends ZIOSpecDefault {

  private val key      = Base64.getEncoder.encodeToString(Array.tabulate(32)(n => (n * 5).toByte))
  private val previous = Base64.getEncoder.encodeToString(Array.tabulate(32)(n => (n * 9).toByte))

  private val valid = Map(
    "DATABASE_HOST"     -> "db.internal",
    "DATABASE_NAME"     -> "api",
    "DATABASE_USER"     -> "api_bank_sync",
    "DATABASE_PASSWORD" -> "correct, horse",
    "BANK_TOKENS_KEY"   -> key
  )

  private def load(settings: Map[String, String]) =
    ConfigProvider.fromMap(settings).load(BankSyncConfig.config)

  private def refused(settings: Map[String, String]) =
    load(settings).flip.map(SettingReader.describeErrors(_).map((name, _) => name))

  def spec = suite("BankSyncConfig")(
    test("reads required key, optional previous key, max stored, and metrics port") {
      for {
        basic    <- load(valid)
        rotating <-
          load(
            valid ++ Map(
              "BANK_TOKENS_PREVIOUS_KEY" -> previous,
              "MAX_STORED_PER_USER"      -> "10000",
              "DATABASE_POOL_SIZE"       -> "5",
              "METRICS_PORT"             -> "9465"
            )
          )
      } yield assertTrue(
        basic.bankTokenKeys.previousKey.isEmpty,
        basic.usage.maxStored.value == 25000L,
        basic.metrics.port.value == 9464,
        rotating.bankTokenKeys.previousKey.isDefined,
        rotating.usage.maxStored.value == 10000L,
        rotating.metrics.port.value == 9465,
        rotating.database.poolSize.value == 5,
        !rotating.toString.contains(key),
        !rotating.toString.contains(previous)
      )
    },
    test("refuses missing BANK_TOKENS_KEY") {
      refused(valid - "BANK_TOKENS_KEY").map(found => assertTrue(found == List("BANK_TOKENS_KEY")))
    }
  )

}
