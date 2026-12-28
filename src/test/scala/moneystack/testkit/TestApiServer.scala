package moneystack.testkit

import zio.*

import moneystack.config.money.MoneyConfig
import moneystack.model.money.CurrencyCode
import moneystack.FeatureLayers
import resourceserver.testkit.{TestDatabase, TestResourceServer}

/**
  * The whole server with our API, running, and a client of it.
  */
object TestApiServer {

  def start(database: Option[TestDatabase] = None): RIO[Scope, TestResourceServer] =
    TestResourceServer.start(
      database = database,
      api = FeatureLayers.api(MoneyConfig(CurrencyCode.USD), _)
    )

}
