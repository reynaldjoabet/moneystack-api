package moneystack.service.notification

import java.security.SecureRandom
import java.util.UUID

import zio.*

import moneystack.model.{Email, Title}
import moneystack.model.error.NotificationError
import moneystack.model.notification.*
import moneystack.repository.notification.NotificationRepository
import resourceserver.model.jose.Subject

/**
  * The notifications of a user, and how they want to get them.
  *
  * @param vapidPublicKey
  *   what browsers need to subscribe. None when push messages are not set up
  */
final class NotificationService(
    notificationRepository: NotificationRepository,
    val vapidPublicKey: Option[VapidPublicKey]
) {

  import NotificationService.*

  def notifications(user: Subject): UIO[List[Notification]] =
    notificationRepository.list(user, ListSize)

  def markRead(user: Subject, notificationId: NotificationId): IO[NotificationError, Unit] =
    Clock.instant
      .flatMap(notificationRepository.markRead(user, notificationId, _))
      .flatMap(check(_, NotificationError.NotificationNotFound(notificationId)))

  def markAllRead(user: Subject): UIO[Int] =
    Clock.instant.flatMap(notificationRepository.markAllRead(user, _))

  def dismiss(user: Subject, notificationId: NotificationId): IO[NotificationError, Unit] =
    notificationRepository
      .dismiss(user, notificationId)
      .flatMap(check(_, NotificationError.NotificationNotFound(notificationId)))

  /**
    * One for each kind.
    */
  def preferences(user: Subject): UIO[List[NotificationPreference]] =
    notificationRepository
      .preferences(user)
      .map(notificationPreferences =>
        NotificationKind.values.toList.map(kind =>
          notificationPreferences.find(_.kind == kind).getOrElse(NotificationPreference.usual(kind))
        )
      )

  def savePreference(
      user: Subject,
      notificationPreference: NotificationPreference
  ): UIO[NotificationPreference] = {
    val consistentPreference = notificationPreference.consistent
    notificationRepository.savePreference(user, consistentPreference).as(consistentPreference)
  }

  def emailAddress(user: Subject): UIO[Option[EmailAddress]] =
    notificationRepository.emailAddress(user)

  /**
    * Sends a code to the address. Notifications are sent there after [[verifyEmail]].
    */
  def setEmail(user: Subject, email: Email): IO[NotificationError, EmailAddress] =
    for {
      now  <- Clock.instant
      code <- ZIO.succeed(EmailCode.assume(f"${secureRandom.nextInt(100_000_000)}%08d"))
      _    <- notificationRepository
             .setEmail(user, email, code, now)
             .flatMap(check(_, NotificationError.TooManyEmailCodes))
    } yield EmailAddress(email, verified = false)

  def verifyEmail(user: Subject, emailCode: EmailCode): IO[NotificationError, Unit] =
    Clock.instant
      .flatMap(notificationRepository.verifyEmail(user, emailCode, _))
      .flatMap(check(_, NotificationError.WrongEmailCode))

  def removeEmail(user: Subject): UIO[Unit] = notificationRepository.removeEmail(user)

  def pushDevices(user: Subject): UIO[List[PushDevice]] = notificationRepository.pushDevices(user)

  def subscribe(
      user: Subject,
      newPushSubscription: NewPushSubscription
  ): IO[NotificationError, PushDevice] =
    for {
      publicKey <- ZIO.fromOption(vapidPublicKey).orElseFail(NotificationError.WebPushUnavailable)
      now       <- Clock.instant
      id        <- ZIO.succeed(PushSubscriptionId.assume(UUID.randomUUID()))
      device     = PushDevice(id, newPushSubscription.label.getOrElse(Title("Browser")), now)
      saved     <- notificationRepository
                 .subscribe(user, device, newPushSubscription, publicKey)
                 .someOrFail(NotificationError.TooManyPushSubscriptions)
    } yield saved

  def unsubscribe(
      user: Subject,
      pushSubscriptionId: PushSubscriptionId
  ): IO[NotificationError, Unit] =
    notificationRepository
      .unsubscribe(user, pushSubscriptionId)
      .flatMap(check(_, NotificationError.PushSubscriptionNotFound(pushSubscriptionId)))

  private def check(ok: Boolean, error: NotificationError): IO[NotificationError, Unit] =
    ZIO.fail(error).unless(ok).unit

}

object NotificationService {

  private val ListSize = 50

  // What it makes can't be foreseen, unlike what zio.Random makes
  private val secureRandom = SecureRandom()

  def layer(
      vapidPublicKey: Option[VapidPublicKey]
  ): URLayer[NotificationRepository, NotificationService] =
    ZLayer.fromFunction(NotificationService(_: NotificationRepository, vapidPublicKey))

}
