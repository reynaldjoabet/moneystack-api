package moneystack.config

import java.util.concurrent.TimeUnit.SECONDS

import zio.Config

import moneystack.client.webpush.VapidKeys
import moneystack.model.notification.VapidPublicKey
import moneystack.model.Email
import resourceserver.config.database.DatabaseConfig
import resourceserver.config.metrics.MetricsConfig
import resourceserver.config.SettingReader
import resourceserver.model.database.PoolSize
import resourceserver.model.NonNegativeDuration

/**
  * The settings of the worker that sends notifications.
  *
  * @param database
  *   its user should only have rights on what the worker needs
  * @param resend
  *   None sends no emails
  * @param vapidKeys
  *   None sends no push messages. The API needs the public one, too
  */
final case class NotificationConfig(
    database: DatabaseConfig,
    resend: Option[ResendConfig],
    vapidKeys: Option[VapidKeys],
    metrics: MetricsConfig
)

object NotificationConfig {

  // What a header can hold
  private val Key = "[A-Za-z0-9_-]{8,200}".r

  // Without spaces or signs that would end the value early
  private val Contact = "(mailto:[^\\s@]+@[^\\s@]+|https://\\S+)".r

  private val KeySetting        = "RESEND_API_KEY"
  private val FromSetting       = "RESEND_FROM_EMAIL"
  private val PublicKeySetting  = "VAPID_PUBLIC_KEY"
  private val PrivateKeySetting = "VAPID_PRIVATE_KEY"
  private val SubjectSetting    = "VAPID_SUBJECT"

  private val resend: Config[Option[ResendConfig]] =
    (SettingReader
      .secret(KeySetting)(text =>
        Either.cond(Key.matches(text), Config.Secret(text), "Should be a key of Resend")
      )
      .optional ++ SettingReader.text(FromSetting)(Email.either).optional).mapOrFail {
      case (None, None)               => Right(None)
      case (Some(apiKey), Some(from)) => Right(Some(ResendConfig(apiKey, from)))
      case (apiKey, from)             =>
        Left(SettingGroup.incomplete(KeySetting -> apiKey.isDefined, FromSetting -> from.isDefined))
    }

  private val vapidKeys: Config[Option[VapidKeys]] =
    (SettingReader.text(PublicKeySetting)(VapidPublicKey.either).optional ++
      SettingReader.secret(PrivateKeySetting)(text => Right(Config.Secret(text))).optional ++
      SettingReader
        .text(SubjectSetting)(text =>
          Either.cond(Contact.matches(text), text, "Should start with mailto: or https://")
        )
        .optional).mapOrFail {
      case (None, None, None)                                 => Right(None)
      case (Some(publicKey), Some(privateKey), Some(contact)) =>
        VapidKeys
          .either(publicKey, privateKey.stringValue, contact)
          .map(Some(_))
          .left
          .map(SettingReader.invalidSetting(PrivateKeySetting, _))
      case (publicKey, privateKey, contact) =>
        Left(
          SettingGroup.incomplete(
            PublicKeySetting  -> publicKey.isDefined,
            PrivateKeySetting -> privateKey.isDefined,
            SubjectSetting    -> contact.isDefined
          )
        )
    }

  val config: Config[NotificationConfig] =
    (JobDatabaseConfig.config ++ resend ++ vapidKeys ++ MetricsConfig.config).map(
      (database, resend, vapidKeys, metrics) =>
        NotificationConfig(
          // One to look for what is due, and some to record what was sent
          database.copy(poolSize = PoolSize(3), callTimeout = NonNegativeDuration(30, SECONDS)),
          resend,
          vapidKeys,
          metrics
        )
    )

}
