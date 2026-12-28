package moneystack

import zio.*
import zio.http.Client

import moneystack.coingecko.CoinGeckoClient
import moneystack.config.PriceConfig
import moneystack.model.portfolio.PriceProvider
import moneystack.prices.PriceClient
import moneystack.repository.portfolio.PriceSourceRepository
import moneystack.service.portfolio.PriceUpdateService
import moneystack.yahoofinance.YahooFinanceClient
import resourceserver.infra.{CommonDatabase, CommonHttpClient}

/**
  * Loads the prices of all assets that have a price source, once. `deploy/prices` runs it every
  * day.
  */
object PriceJob extends JobApp(PriceConfig.config) {

  def work(priceConfig: PriceConfig): RIO[Scope, Unit] =
    for {
      database <- CommonDatabase.scoped(priceConfig.database)
      _        <- database.requireTables(List("portfolio.quotes", "portfolio.price_sources"))
      client   <- CommonHttpClient.verifying().build.map(_.get[Client])
      yahoo     = Option.when[(PriceProvider, PriceClient)](priceConfig.yahooFinanceEnabled)(
                PriceProvider.Yahoo -> YahooFinanceClient.withLimits(client)
              )
      coinGecko = PriceProvider.CoinGecko -> CoinGeckoClient.withLimits(
                    client,
                    priceConfig.coinGeckoApiKey
                  )
      _ <- PriceUpdateService(PriceSourceRepository(database), yahoo.toMap + coinGecko).update
             .mapError(failure => IllegalStateException(s"The prices were not loaded: $failure"))
    } yield ()

}
