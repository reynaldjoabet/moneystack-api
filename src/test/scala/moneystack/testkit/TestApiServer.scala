package moneystack.testkit

import zio.*

import moneystack.config.money.MoneyConfig
import moneystack.config.usage.UsageConfig
import moneystack.model.money.CurrencyCode
import moneystack.model.usage.StorageUnits
import moneystack.FeatureLayers
import resourceserver.model.RequestLimit
import resourceserver.testkit.{TestDatabase, TestResourceServer}

/**
  * The whole server with our API, running, and a client of it.
  */
object TestApiServer {

  /**
    * More requests than real users may send: many tests send one request often at the same moment.
    */
  val Usage: UsageConfig = UsageConfig(RequestLimit(50), StorageUnits(50000L), RequestLimit(50))

  def start(
      database: Option[TestDatabase] = None,
      usage: UsageConfig = Usage
  ): RIO[Scope, TestResourceServer] =
    TestResourceServer.start(
      database = database,
      api = FeatureLayers.api(MoneyConfig(CurrencyCode.USD), usage, _)
    )

}
