package moneystack.config

import zio.Config

import moneystack.config.money.MoneyConfig
import resourceserver.config.ServerConfig

/**
  * The settings of the server and our own.
  */
final case class ApplicationConfig(server: ServerConfig, money: MoneyConfig)

object ApplicationConfig {

  val config: Config[ApplicationConfig] =
    (ServerConfig.config ++ MoneyConfig.config).map(ApplicationConfig(_, _))

}
