package moneystack.job

import zio.*
import zio.http.Client

import moneystack.client.coingecko.CoinGeckoClient
import moneystack.client.prices.PriceClient
import moneystack.client.yahoofinance.YahooFinanceClient
import moneystack.config.PriceConfig
import moneystack.model.portfolio.PriceProvider
import moneystack.repository.portfolio.PriceSourceRepository
import moneystack.repository.UserDatabase
import moneystack.service.portfolio.PriceUpdateService
import resourceserver.infra.{HttpClient, PostgresDatabase}

/**
  * Loads the prices of all assets that have a price source, once. `deploy/prices` runs it every
  * day.
  */
object PriceJob extends JobApp(PriceConfig.config) {

  def work(priceConfig: PriceConfig): RIO[Scope, Unit] =
    for {
      database     <- PostgresDatabase.scoped(priceConfig.database)
      _            <- database.requireTables(List("portfolio.quotes", "portfolio.price_sources"))
      userDatabase <- UserDatabase.make(database)
      client       <- HttpClient.verifying().build.map(_.get[Client])
      yahoo         = Option.when[(PriceProvider, PriceClient)](priceConfig.yahooFinanceEnabled)(
                PriceProvider.Yahoo -> YahooFinanceClient.withLimits(client)
              )
      coinGecko = PriceProvider.CoinGecko -> CoinGeckoClient.withLimits(
                    client,
                    priceConfig.coinGeckoApiKey
                  )
      _ <- PriceUpdateService(PriceSourceRepository(userDatabase), yahoo.toMap + coinGecko).update
             .mapError(failure => IllegalStateException(s"The prices were not loaded: $failure"))
    } yield ()

}
