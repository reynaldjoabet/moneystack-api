package moneystack.testkit

import zio.*

import moneystack.attachments.AttachmentStorage
import moneystack.config.ApplicationConfig.{MoneyConfig, UsageConfig}
import moneystack.model.money.CurrencyCode
import moneystack.model.notification.VapidPublicKey
import moneystack.model.usage.StorageUnits
import moneystack.service.budget.BankConnectionService
import moneystack.FeatureLayers
import resourceserver.model.ConcurrentRequestLimit
import resourceserver.testkit.{TestDatabase, TestResourceServer}

/**
  * The whole server with our API, running, and a client of it. See [[NanosecondCheck]] for its
  * clock.
  */
object TestApiServer {

  /**
    * More requests than real users may send: many tests send one request often at the same moment.
    */
  val Usage: UsageConfig =
    UsageConfig(ConcurrentRequestLimit(50), StorageUnits(50000L), ConcurrentRequestLimit(50))

  def start(
      database: Option[TestDatabase] = None,
      usageConfig: UsageConfig = Usage,
      vapidPublicKey: Option[VapidPublicKey] = Some(TestPushKeys.vapidPublicKey),
      attachmentStorage: Option[AttachmentStorage] = None,
      bankAccess: Option[BankConnectionService.BankAccess] = None
  ): RIO[Scope, TestResourceServer] =
    ZIO.withClock(NanosecondCheck.clock)(
      TestResourceServer.start(
        testDatabase = database,
        api = FeatureLayers
          .api(
            MoneyConfig(CurrencyCode.USD),
            usageConfig,
            vapidPublicKey,
            attachmentStorage,
            bankAccess,
            _
          )
          .map(NanosecondCheck.refusing)
      )
    )

}
