package moneystack.config

import zio.Config

import moneystack.banks.BankTokenCipher
import moneystack.model.money.CurrencyCode
import moneystack.model.notification.VapidPublicKey
import moneystack.model.usage.StorageUnits
import resourceserver.config.{ServerConfig, SettingReader}
import resourceserver.model.database.DatabaseUser
import resourceserver.model.ConcurrentRequestLimit

/**
  * The settings of the server and our own.
  *
  * @param vapidPublicKey
  *   what browsers need to subscribe to push messages, which `NotificationWorker` signs with the
  *   private key of the same pair. None when push messages are not set up
  * @param attachments
  *   None when transactions can have no files
  * @param bankTokenCipher
  *   None when users can't connect their banks
  * @param migration
  *   None unless the server brings the tables up to date itself, in development
  */
final case class ApplicationConfig(
    server: ServerConfig,
    money: ApplicationConfig.MoneyConfig,
    usage: ApplicationConfig.UsageConfig,
    vapidPublicKey: Option[VapidPublicKey],
    attachments: Option[AttachmentConfig],
    bankTokenCipher: Option[BankTokenCipher],
    migration: Option[ApplicationConfig.MigrationConfig]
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

  // After those above, because an object sets its values from top to bottom
  val config: Config[ApplicationConfig] =
    (ServerConfig.config ++ money ++ usage ++ vapidPublicKey ++ AttachmentConfig.config ++ BankConfig.config ++ MigrationConfig.config)
      .map(ApplicationConfig(_, _, _, _, _, _, _))

  /**
    * @param baseCurrency
    *   what the books are kept in, and what amounts are shown in when a request does not name a
    *   currency. It cannot change once the ledger has accounts: the server then refuses to start
    */
  private[moneystack] final case class MoneyConfig(baseCurrency: CurrencyCode)

  /**
    * What users may take of a server that they share.
    *
    * @param maxRequests
    *   how many requests of one user each server works on at the same moment
    * @param maxStored
    *   how much one user may keep in the portfolio and the budget together
    * @param maxHeavy
    *   how many requests that load much of a user's data each server works on at the same moment,
    *   for all users together
    */
  private[moneystack] final case class UsageConfig(
      maxRequests: ConcurrentRequestLimit,
      maxStored: StorageUnits,
      maxHeavy: ConcurrentRequestLimit
  ) derives CanEqual

  /**
    * The login of the user that owns the tables. With it, the server brings them up to date when it
    * starts. Only for development: in production a job does that, so that a server that is broken
    * into cannot change the tables or the books.
    *
    * @param password
    *   has no default
    */
  private[moneystack] final case class MigrationConfig(owner: DatabaseUser, password: Config.Secret)

  private[moneystack] object MigrationConfig {

    private val OwnerSetting: String    = "DATABASE_OWNER"
    private val PasswordSetting: String = "DATABASE_OWNER_PASSWORD"

    // ServerConfig checks the word. Read here as well, so that this is reported together with every other mistake
    private val isDevelopment: Config[Boolean] =
      Config.string("ENVIRONMENT").withDefault("production").map(_ == "development")

    /**
      * None when both settings are left out: the tables must then be there already.
      */
    val config: Config[Option[MigrationConfig]] =
      (isDevelopment ++
        SettingReader.text(OwnerSetting)(DatabaseUser.either).optional ++
        SettingReader
          .secret(PasswordSetting)(text =>
            Either.cond(text.nonEmpty, Config.Secret(text), "Should not be empty")
          )
          .optional).mapOrFail {
        case (_, None, None)                     => Right(None)
        case (true, Some(owner), Some(password)) => Right(Some(MigrationConfig(owner, password)))
        case (true, Some(_), None)               => missing(PasswordSetting, OwnerSetting)
        case (true, None, Some(_))               => missing(OwnerSetting, PasswordSetting)
        case (false, Some(_), None)              => Left(onlyInDevelopment(OwnerSetting))
        case (false, None, Some(_))              => Left(onlyInDevelopment(PasswordSetting))
        case (false, Some(_), Some(_))           =>
          Left(
            Config.Error.And(onlyInDevelopment(OwnerSetting), onlyInDevelopment(PasswordSetting))
          )
      }

    private def missing(name: String, other: String): Either[Config.Error, Nothing] =
      Left(SettingReader.refused(name, s"Should be set together with $other"))

    private def onlyInDevelopment(name: String): Config.Error =
      SettingReader.refused(name, "Should only be set with ENVIRONMENT=development")

  }

}
