package moneystack.config

import zio.Config

import moneystack.config.money.MoneyConfig
import moneystack.config.usage.UsageConfig
import resourceserver.config.ServerConfig

/**
  * The settings of the server and our own.
  */
final case class ApplicationConfig(server: ServerConfig, money: MoneyConfig, usage: UsageConfig)

object ApplicationConfig {

  val config: Config[ApplicationConfig] =
    (ServerConfig.config ++ MoneyConfig.config ++ UsageConfig.config)
      .map(ApplicationConfig(_, _, _))

}
