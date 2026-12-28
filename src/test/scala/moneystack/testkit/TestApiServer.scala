package moneystack.testkit

import zio.*

import moneystack.config.ApplicationConfig.{MoneyConfig, UsageConfig}
import moneystack.model.money.CurrencyCode
import moneystack.model.usage.StorageUnits
import moneystack.FeatureLayers
import resourceserver.model.ConcurrentRequestLimit
import resourceserver.testkit.{TestDatabase, TestResourceServer}

/**
  * The whole server with our API, running, and a client of it.
  */
object TestApiServer {

  /**
    * More requests than real users may send: many tests send one request often at the same moment.
    */
  val Usage: UsageConfig =
    UsageConfig(ConcurrentRequestLimit(50), StorageUnits(50000L), ConcurrentRequestLimit(50))

  def start(
      database: Option[TestDatabase] = None,
      usageConfig: UsageConfig = Usage
  ): RIO[Scope, TestResourceServer] =
    TestResourceServer.start(
      testDatabase = database,
      api = FeatureLayers.api(MoneyConfig(CurrencyCode.USD), usageConfig, _)
    )

}
