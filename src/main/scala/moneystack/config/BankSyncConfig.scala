package moneystack.config

import java.util.concurrent.TimeUnit.SECONDS

import zio.Config

import moneystack.model.StorageUnits
import resourceserver.config.database.DatabaseConfig
import resourceserver.config.metrics.MetricsConfig
import resourceserver.config.SettingReader
import resourceserver.model.{ConcurrentRequestLimit, PositiveDuration}
import resourceserver.model.database.PoolSize

/**
  * The settings of the worker that synchronizes users' bank connections.
  */
final case class BankSyncConfig(
    database: DatabaseConfig,
    bankTokenKeys: BankTokenKeys,
    usage: UsageConfig,
    metrics: MetricsConfig
)

object BankSyncConfig {

  private val maxStored: Config[StorageUnits] =
    SettingReader
      .number("MAX_STORED_PER_USER")(number => StorageUnits.either(number.toLong))
      .withDefault(StorageUnits(25000L))

  val config: Config[BankSyncConfig] =
    (DatabaseConfig.config ++ BankConfig.required ++ maxStored ++ MetricsConfig.config).map(
      (database, bankTokenKeys, maxStored, metrics) =>
        BankSyncConfig(
          // Room for parallel sync batches plus storage checks
          database.copy(poolSize = PoolSize(6), callTimeout = PositiveDuration(30, SECONDS)),
          bankTokenKeys,
          UsageConfig(ConcurrentRequestLimit(6), maxStored, ConcurrentRequestLimit(8)),
          metrics
        )
    )

}
