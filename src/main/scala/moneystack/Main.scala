package moneystack

import zio.*

import moneystack.config.ApplicationConfig
import resourceserver.http.ApiDefinition
import resourceserver.infra.CommonDatabase
import resourceserver.ResourceServerApp

object Main extends ResourceServerApp[ApplicationConfig](ApplicationConfig.config, _.server) {

  def api(
      config: ApplicationConfig,
      database: Option[CommonDatabase]
  ): ZIO[Scope, Throwable, ApiDefinition] = FeatureLayers.api(config.money, config.usage, database)

}
