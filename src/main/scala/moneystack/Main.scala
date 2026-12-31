package moneystack

import zio.*
import zio.http.Client

import moneystack.attachments.{AttachmentStorage, DirectoryAttachmentStorage, StagedUpload}
import moneystack.client.s3.S3AttachmentStorage
import moneystack.config.{ApplicationConfig, AttachmentConfig}
import moneystack.service.budget.{AttachmentService, BankAccess}
import resourceserver.config.dpop.ProofStoreConfig
import resourceserver.http.ApiDefinition
import resourceserver.infra.{HttpClient, PostgresDatabase}
import resourceserver.ResourceServerApp

object Main extends ResourceServerApp[ApplicationConfig](ApplicationConfig.config, _.server) {

  def api(
      applicationConfig: ApplicationConfig,
      database: Option[PostgresDatabase]
  ): ZIO[Scope, Throwable, ApiDefinition] =
    for {
      attachmentStorage <- ZIO.foreach(applicationConfig.attachments)(attachmentStorage)
      _                 <- StagedUpload.monitorDisk.when(attachmentStorage.isDefined)
      bankAccess        <- ZIO.foreach(applicationConfig.bankTokenKeys)(BankAccess.scoped)
      apiDefinition     <- FeatureLayers.api(
                         applicationConfig.money,
                         applicationConfig.usage,
                         applicationConfig.vapidPublicKey,
                         attachmentStorage,
                         bankAccess,
                         database,
                         applicationConfig.marketDataClientIds
                       )
    } yield apiDefinition

  private def attachmentStorage(attachmentConfig: AttachmentConfig): RIO[Scope, AttachmentStorage] =
    attachmentConfig match {
      case AttachmentConfig.InDirectory(directory) => DirectoryAttachmentStorage.make(directory)
      case AttachmentConfig.InBucket(s3Config)     =>
        HttpClient
          .verifying()
          .build
          .map(client =>
            S3AttachmentStorage.withLimits(client.get[Client], s3Config, AttachmentService.MaxBytes)
          )
    }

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
