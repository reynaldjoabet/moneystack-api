package moneystack.config

import zio.Config

import resourceserver.config.database.DatabaseConfig
import resourceserver.config.SettingReader
import resourceserver.model.database.DatabaseTls

/**
  * Jobs load their own database settings without going through ServerConfig.
  */
private[config] object JobDatabaseConfig {

  private val development = SettingReader
    .oneOf("ENVIRONMENT")("production" -> false, "development" -> true)
    .withDefault(false)

  val config: Config[DatabaseConfig] =
    (DatabaseConfig.config ++ development).mapOrFail { (database, isDevelopment) =>
      Either.cond(
        isDevelopment || database.tls == DatabaseTls.Verified,
        database,
        SettingReader.invalidSetting(
          "DATABASE_TLS",
          "Should be verified, unless ENVIRONMENT=development"
        )
      )
    }

}
