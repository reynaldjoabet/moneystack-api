package moneystack

import zio.*
import zio.http.Client

import moneystack.attachments.{AttachmentStorage, DirectoryAttachmentStorage}
import moneystack.client.akahu.AkahuClient
import moneystack.client.lunchflow.LunchFlowClient
import moneystack.client.monobank.MonobankClient
import moneystack.client.s3.S3AttachmentStorage
import moneystack.client.simplefin.SimpleFinClient
import moneystack.config.{ApplicationConfig, AttachmentConfig, BankTokenKey}
import moneystack.infra.PublicHttpClient
import moneystack.model.budget.BankProvider
import moneystack.service.budget.{AttachmentService, BankAccess, BankTokenCipher}
import resourceserver.config.dpop.ProofStoreConfig
import resourceserver.http.ApiDefinition
import resourceserver.infra.{CommonDatabase, CommonHttpClient}
import resourceserver.ResourceServerApp

object Main extends ResourceServerApp[ApplicationConfig](ApplicationConfig.config, _.server) {

  def api(
      applicationConfig: ApplicationConfig,
      database: Option[CommonDatabase]
  ): ZIO[Scope, Throwable, ApiDefinition] =
    for {
      attachmentStorage <- ZIO.foreach(applicationConfig.attachments)(attachmentStorage)
      bankAccess        <- ZIO.foreach(applicationConfig.bankTokenKey)(bankAccess)
      apiDefinition     <- FeatureLayers.api(
                         applicationConfig.money,
                         applicationConfig.usage,
                         applicationConfig.vapidPublicKey,
                         attachmentStorage,
                         bankAccess,
                         database
                       )
    } yield apiDefinition

  private def attachmentStorage(attachmentConfig: AttachmentConfig): RIO[Scope, AttachmentStorage] =
    attachmentConfig match {
      case AttachmentConfig.InDirectory(directory) => DirectoryAttachmentStorage.make(directory)
      case AttachmentConfig.InBucket(s3Config)     =>
        CommonHttpClient
          .verifying()
          .build
          .map(client =>
            S3AttachmentStorage.withLimits(client.get[Client], s3Config, AttachmentService.MaxBytes)
          )
    }

  private def bankAccess(bankTokenKey: BankTokenKey): RIO[Scope, BankAccess] =
    PublicHttpClient
      // Users say where their SimpleFIN server is
      .verifying()
      .build
      .map(_.get[Client])
      .map(client =>
        BankAccess(
          BankTokenCipher(bankTokenKey),
          {
            case BankProvider.SimpleFin => SimpleFinClient.withLimits(client)
            case BankProvider.LunchFlow => LunchFlowClient.withLimits(client)
            case BankProvider.Monobank  => MonobankClient.withLimits(client)
            case BankProvider.Akahu     => AkahuClient.withLimits(client)
          }
        )
      )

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
