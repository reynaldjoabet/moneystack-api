package moneystack.config

import zio.Config

import moneystack.model.money.CurrencyCode
import moneystack.model.notification.VapidPublicKey
import moneystack.model.StorageUnits
import resourceserver.config.{ServerConfig, SettingReader}
import resourceserver.model.ConcurrentRequestLimit

/**
  * The settings of the server and our own.
  *
  * @param vapidPublicKey
  *   what browsers need to subscribe to push messages, which `NotificationWorker` signs with the
  *   private key of the same pair. None when push messages are not set up
  * @param attachments
  *   None when transactions can have no files
  * @param bankTokenKeys
  *   None when users can't connect their banks
  * @param migration
  *   None unless the server brings the tables up to date itself, in development
  */
final case class ApplicationConfig(
    server: ServerConfig,
    money: MoneyConfig,
    usage: UsageConfig,
    vapidPublicKey: Option[VapidPublicKey],
    attachments: Option[AttachmentConfig],
    bankTokenKeys: Option[BankTokenKeys],
    migration: Option[MigrationConfig],
    marketDataClientIds: Option[Set[String]] = None
)

object ApplicationConfig {

  private val money: Config[MoneyConfig] =
    SettingReader
      .text("BASE_CURRENCY")(CurrencyCode.either)
      .withDefault(CurrencyCode.USD)
      .map(MoneyConfig(_))

  private val usage: Config[UsageConfig] =
    (SettingReader
      .number("MAX_REQUESTS_PER_USER")(ConcurrentRequestLimit.either)
      .withDefault(ConcurrentRequestLimit(6)) ++
      SettingReader
        .number("MAX_STORED_PER_USER")(number => StorageUnits.either(number.toLong))
        .withDefault(StorageUnits(25000L)) ++
      SettingReader
        .number("MAX_HEAVY_REQUESTS")(ConcurrentRequestLimit.either)
        .withDefault(ConcurrentRequestLimit(8))).map(UsageConfig(_, _, _))

  private val vapidPublicKey: Config[Option[VapidPublicKey]] =
    SettingReader.text("VAPID_PUBLIC_KEY")(VapidPublicKey.either).optional

  private val marketDataClientIds: Config[Option[Set[String]]] =
    SettingReader
      .text("MARKET_DATA_CLIENT_IDS") { raw =>
        val parts = raw.split(",", -1).toList.map(_.trim)
        if (parts.exists(_.isEmpty))
          Left("must be a comma-separated list of non-empty client ids")
        else Right(parts.toSet)
      }
      .optional

  // After those above, because an object sets its values from top to bottom
  val config: Config[ApplicationConfig] =
    (ServerConfig.config ++ money ++ usage ++ vapidPublicKey ++ AttachmentConfig.config ++ BankConfig.config ++ MigrationConfig.config ++ marketDataClientIds)
      .map(ApplicationConfig(_, _, _, _, _, _, _, _))

}
