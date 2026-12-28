package moneystack.model.notification

import java.time.Instant
import java.util.UUID

import moneystack.model.text.{Email, Title}
import moneystack.model.KeyedEnum
import resourceserver.model.jose.Subject

enum NotificationKind(val key: String) derives CanEqual {

  /**
    * A recurring transaction is due soon.
    */
  case PaymentReminder extends NotificationKind("payment_reminder")

  /**
    * Somebody wants to share an account.
    */
  case Invitation extends NotificationKind("invitation")

  /**
    * An asset reached the price that the user waits for.
    */
  case PriceAlert extends NotificationKind("price_alert")

  /**
    * A bank connection stopped working.
    */
  case BankConnection extends NotificationKind("bank_connection")

}

object NotificationKind extends KeyedEnum[NotificationKind] { def key(a: NotificationKind) = a.key }

enum NotificationChannel(val key: String) derives CanEqual {

  case Email   extends NotificationChannel("email")
  case WebPush extends NotificationChannel("web_push")

}

object NotificationChannel extends KeyedEnum[NotificationChannel] {
  def key(a: NotificationChannel) = a.key
}

/**
  * @param subjectId
  *   what it is about: the recurring transaction, the account, the price alert or the bank
  *   connection. It can be gone already
  */
final case class Notification(
    id: NotificationId,
    kind: NotificationKind,
    title: String,
    body: Option[String],
    subjectId: Option[UUID],
    createdAt: Instant,
    readAt: Option[Instant]
)

/**
  * What to tell a user, unless they don't want to know.
  *
  * @param title
  *   can reach somebody by email, so it never has text that another user wrote
  * @param deduplicationKey
  *   the same one is told to a user only once
  */
final case class NewNotification(
    userId: Subject,
    kind: NotificationKind,
    title: String,
    body: Option[String],
    subjectId: Option[UUID],
    deduplicationKey: String
)

/**
  * Which ways a user wants to hear of one kind of thing.
  */
final case class NotificationPreference(
    kind: NotificationKind,
    inApp: Boolean,
    email: Boolean,
    webPush: Boolean
) derives CanEqual {

  /**
    * A push message leads to its notification in the app, so it has to be there.
    */
  def consistent: NotificationPreference = copy(inApp = inApp || webPush)

}

object NotificationPreference {

  /**
    * For a kind that a user has not decided about.
    */
  def usual(notificationKind: NotificationKind): NotificationPreference =
    NotificationPreference(notificationKind, inApp = true, email = true, webPush = true)

}

/**
  * @param verified
  *   whether the user has shown that they get what is sent there. Until then nothing is, except the
  *   code
  */
final case class EmailAddress(email: Email, verified: Boolean) derives CanEqual

/**
  * A browser of a user, without what is needed to send to it.
  */
final case class PushDevice(id: PushSubscriptionId, label: Title, createdAt: Instant)

/**
  * What a browser gives a page that may show notifications, as in the JSON of its
  * `PushSubscription`.
  */
final case class NewPushSubscription(
    endpoint: PushEndpoint,
    keys: NewPushSubscription.Keys,
    label: Option[Title]
)

object NewPushSubscription {
  final case class Keys(p256dh: PushPublicKey, auth: PushAuthSecret)
}

/**
  * What has to be sent, reserved for one worker.
  *
  * @param attempts
  *   how many tries there were with this one. The result only counts while no other worker has
  *   taken it
  */
final case class DueDelivery(
    id: DeliveryId,
    attempts: Int,
    notificationId: NotificationId,
    kind: NotificationKind,
    title: String,
    body: Option[String],
    subjectId: Option[UUID],
    target: DeliveryTarget
)

enum DeliveryTarget {

  case ByEmail(email: Email)
  case ByWebPush(pushTarget: PushTarget)

}

final case class PushTarget(
    id: PushSubscriptionId,
    endpoint: PushEndpoint,
    publicKey: PushPublicKey,
    authSecret: PushAuthSecret
)

/**
  * A code to send, reserved as a [[DueDelivery]].
  */
final case class DueEmailCode(userId: Subject, attempts: Int, email: Email, code: EmailCode)

enum NotificationError derives CanEqual {

  case NotificationNotFound(id: NotificationId)
  case PushSubscriptionNotFound(id: PushSubscriptionId)

  /**
    * The server has no key to sign push messages with.
    */
  case WebPushUnavailable
  case TooManyPushSubscriptions
  case TooManyEmailCodes

  /**
    * Also when it is too old or was tried too often.
    */
  case WrongEmailCode

}
