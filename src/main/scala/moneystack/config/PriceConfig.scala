package moneystack.config

import java.util.concurrent.TimeUnit.SECONDS

import zio.Config

import resourceserver.config.database.DatabaseConfig
import resourceserver.config.SettingReader
import resourceserver.model.database.PoolSize
import resourceserver.model.NonNegativeDuration

/**
  * The settings of the job that loads prices.
  *
  * @param database
  *   its user should only have rights on the prices
  * @param yahooFinanceEnabled
  *   whether to load from Yahoo Finance, which gives no permission for it in writing
  * @param coinGeckoApiKey
  *   of the free plan. None loads more slowly
  */
final case class PriceConfig(
    database: DatabaseConfig,
    yahooFinanceEnabled: Boolean,
    coinGeckoApiKey: Option[Config.Secret]
)

object PriceConfig {

  // What a header can hold
  private val Key = "[A-Za-z0-9_-]{8,200}".r

  val config: Config[PriceConfig] =
    (JobDatabaseConfig.config ++
      SettingReader
        .oneOf("YAHOO_FINANCE_ENABLED")("true" -> true, "false" -> false)
        .withDefault(true) ++
      SettingReader
        .secret("COINGECKO_API_KEY")(text =>
          Either.cond(Key.matches(text), Config.Secret(text), "Should be a key of CoinGecko")
        )
        .optional).map((database, yahooFinanceEnabled, coinGeckoApiKey) =>
      PriceConfig(
        // One statement after the other
        database.copy(poolSize = PoolSize(1), callTimeout = NonNegativeDuration(30, SECONDS)),
        yahooFinanceEnabled,
        coinGeckoApiKey
      )
    )

}
