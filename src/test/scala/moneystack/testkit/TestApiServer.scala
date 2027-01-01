package moneystack.testkit

import java.util.concurrent.TimeUnit.SECONDS

import zio.*

import moneystack.attachments.AttachmentStorage
import moneystack.config.{MoneyConfig, UsageConfig}
import moneystack.model.money.CurrencyCode
import moneystack.model.notification.VapidPublicKey
import moneystack.model.StorageUnits
import moneystack.service.budget.BankTokenCipher
import moneystack.FeatureLayers
import resourceserver.model.{ClientId, ConcurrentRequestLimit, NonNegativeDuration}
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
      bankTokenCipher: Option[BankTokenCipher] = None,
      cacheTtl: NonNegativeDuration = NonNegativeDuration(0, SECONDS),
      marketDataClientIds: Option[Set[ClientId]] = None
  ): RIO[Scope, TestResourceServer] =
    ZIO.withClock(NanosecondCheck.clock)(
      TestResourceServer.start(
        testDatabase = database,
        cacheTtl = cacheTtl,
        api = FeatureLayers
          .api(
            MoneyConfig(CurrencyCode.USD),
            usageConfig,
            vapidPublicKey,
            attachmentStorage,
            bankTokenCipher,
            _,
            marketDataClientIds
          )
          .map(NanosecondCheck.refusing)
      )
    )

}
