package moneystack

import zio.*

import moneystack.config.ApplicationConfig
import resourceserver.config.dpop.ProofStoreConfig
import resourceserver.http.ApiDefinition
import resourceserver.infra.CommonDatabase
import resourceserver.ResourceServerApp

object Main extends ResourceServerApp[ApplicationConfig](ApplicationConfig.config, _.server) {

  def api(
      applicationConfig: ApplicationConfig,
      database: Option[CommonDatabase]
  ): ZIO[Scope, Throwable, ApiDefinition] =
    FeatureLayers.api(applicationConfig.money, applicationConfig.usage, database)

  /**
    * In development the tables are made here. In production the job in `deploy/migrations` did it.
    */
  override def beforeStart(applicationConfig: ApplicationConfig): Task[Unit] =
    (applicationConfig.migration, applicationConfig.server.proofStore) match {
      case (Some(migration), ProofStoreConfig.Postgres(database)) =>
        Migrations.run(migration, database)
      case (None, _) | (_, ProofStoreConfig.Memory) => ZIO.unit
    }

}
