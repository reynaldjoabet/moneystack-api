package moneystack.config

import java.util.concurrent.TimeUnit.SECONDS

import zio.Config

import moneystack.model.notification.VapidPublicKey
import moneystack.model.text.Email
import moneystack.webpush.VapidKeys
import resourceserver.config.database.DatabaseConfig
import resourceserver.config.SettingReader
import resourceserver.model.database.PoolSize
import resourceserver.model.PositiveDuration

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
    resend: Option[NotificationConfig.ResendConfig],
    vapidKeys: Option[VapidKeys]
)

object NotificationConfig {

  /**
    * @param from
    *   an address of a domain that was verified at Resend
    */
  final case class ResendConfig(apiKey: Config.Secret, from: Email)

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
          .map(SettingReader.refused(PrivateKeySetting, _))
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
    (DatabaseConfig.config ++ resend ++ vapidKeys).map((database, resend, vapidKeys) =>
      NotificationConfig(
        // One to look for what is due, and some to record what was sent
        database.copy(poolSize = PoolSize(3), callTimeout = PositiveDuration(30, SECONDS)),
        resend,
        vapidKeys
      )
    )

}
