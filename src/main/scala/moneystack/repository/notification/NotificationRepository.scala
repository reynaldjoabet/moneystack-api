package moneystack.repository.notification

import java.time.{Instant, ZoneOffset}

import zio.*

import moneystack.model.notification.*
import moneystack.model.Email
import moneystack.repository.codecs.given
import moneystack.repository.codecs.notification.given
import moneystack.repository.UserDatabase
import resourceserver.model.jose.Subject
import com.augustnagro.magnum.*

/**
  * The notifications of the users, and how they want to get them. Scoped to a user.
  */
final class NotificationRepository(database: UserDatabase) {

  import NotificationRepository.*

  /**
    * The newest ones first.
    */
  def list(user: Subject, limit: Int): UIO[List[Notification]] =
    database.readAs(user)(
      sql"""SELECT id, kind, title, body, subject_id, created_at, read_at FROM notification.notifications
            WHERE user_id = $user AND in_app ORDER BY created_at DESC, id DESC LIMIT $limit"""
        .query[Notification]
        .run()
        .toList
    )

  /**
    * False if the user has no such notification. One that was read already stays read since then.
    */
  def markRead(user: Subject, notificationId: NotificationId, at: Instant): UIO[Boolean] =
    database.transactAs(user)(
      sql"""UPDATE notification.notifications SET read_at = coalesce(read_at, $at)
            WHERE id = $notificationId AND user_id = $user AND in_app""".update.run() == 1
    )

  /**
    * @return
    *   how many were not read before
    */
  def markAllRead(user: Subject, at: Instant): UIO[Int] =
    database.transactAs(user)(
      sql"""UPDATE notification.notifications SET read_at = $at
            WHERE user_id = $user AND in_app AND read_at IS NULL""".update.run()
    )

  /**
    * Takes it out of the list. The row stays until it is old, so that the same thing isn't told
    * again.
    */
  def dismiss(user: Subject, notificationId: NotificationId): UIO[Boolean] =
    database.transactAs(user)(
      sql"""UPDATE notification.notifications SET in_app = false
            WHERE id = $notificationId AND user_id = $user AND in_app""".update.run() == 1
    )

  // ---- preferences ----

  /**
    * Only those that the user has decided about.
    */
  def preferences(user: Subject): UIO[List[NotificationPreference]] =
    database.readAs(user)(
      sql"SELECT kind, in_app, email, web_push FROM notification.preferences WHERE user_id = $user"
        .query[NotificationPreference]
        .run()
        .toList
    )

  def savePreference(user: Subject, notificationPreference: NotificationPreference): UIO[Unit] =
    database
      .transactAs(user)(
        sql"""INSERT INTO notification.preferences (user_id, kind, in_app, email, web_push)
              VALUES ($user, $notificationPreference)
              ON CONFLICT (user_id, kind) DO UPDATE
              SET in_app = EXCLUDED.in_app, email = EXCLUDED.email, web_push = EXCLUDED.web_push""".update
          .run()
      )
      .unit

  // ---- email address ----

  def emailAddress(user: Subject): UIO[Option[EmailAddress]] =
    database.readAs(user)(
      sql"""SELECT email, verified_at IS NOT NULL FROM notification.email_addresses
            WHERE user_id = $user AND email IS NOT NULL"""
        .query[(Email, Boolean)]
        .run()
        .headOption
        .map(EmailAddress(_, _))
    )

  /**
    * Replaces the address of the user with one that is not verified, and has the code sent there.
    * False when they asked for one less than a minute ago, or for 5 on this day: otherwise anybody
    * could have us send any number of emails to anybody.
    */
  def setEmail(user: Subject, email: Email, code: EmailCode, now: Instant): UIO[Boolean] = {
    val expiresAt = now.plus(CodeLifetime)
    val soonest   = now.minus(CodePause)
    val midnight  = now.atZone(ZoneOffset.UTC).toLocalDate.atStartOfDay(ZoneOffset.UTC).toInstant
    database.transactAs(user)(
      sql"""INSERT INTO notification.email_addresses AS stored
              (user_id, email, code, code_expires_at, next_attempt_at, requested_at)
            VALUES ($user, $email, $code, $expiresAt, $now, $now)
            ON CONFLICT (user_id) DO UPDATE
            SET email = EXCLUDED.email, verified_at = NULL, code = EXCLUDED.code, code_expires_at = EXCLUDED.code_expires_at,
                code_sent_at = NULL, send_attempts = 0, next_attempt_at = EXCLUDED.next_attempt_at, tries = 0,
                requested_at = EXCLUDED.requested_at,
                codes_on_day = CASE WHEN stored.requested_at < $midnight THEN 1 ELSE stored.codes_on_day + 1 END
            WHERE stored.requested_at <= $soonest
              AND (stored.requested_at < $midnight OR stored.codes_on_day < $MaxCodesPerDay)""".update
        .run() == 1
    )
  }

  /**
    * Uses up one of the 5 tries, and the code when it is right.
    */
  def verifyEmail(user: Subject, code: EmailCode, now: Instant): UIO[Boolean] =
    database.transactAs(user)(
      // The columns on the right are those from before
      sql"""UPDATE notification.email_addresses
            SET tries = tries + 1,
                verified_at = CASE WHEN code = $code THEN $now::timestamptz END,
                code_expires_at = CASE WHEN code = $code THEN NULL ELSE code_expires_at END,
                code = CASE WHEN code = $code THEN NULL ELSE code END
            WHERE user_id = $user AND code IS NOT NULL AND code_expires_at > $now AND tries < $MaxCodeTries
            RETURNING verified_at IS NOT NULL""".query[Boolean].run().contains(true)
    )

  def removeEmail(user: Subject): UIO[Unit] =
    database
      .transactAs(user)(
        sql"""UPDATE notification.email_addresses
              SET email = NULL, verified_at = NULL, code = NULL, code_expires_at = NULL WHERE user_id = $user""".update
          .run()
      )
      .unit

  // ---- browsers ----

  def pushDevices(user: Subject): UIO[List[PushDevice]] =
    database.readAs(user)(
      sql"""SELECT id, label, created_at FROM notification.push_subscriptions
            WHERE user_id = $user ORDER BY created_at DESC, id""".query[PushDevice].run().toList
    )

  /**
    * Adds the browser. When somebody else was logged in there before, it is no longer theirs. None
    * when the user has as many as one may.
    */
  def subscribe(
      user: Subject,
      pushDevice: PushDevice,
      newPushSubscription: NewPushSubscription,
      vapidPublicKey: VapidPublicKey
  ): UIO[Option[PushDevice]] =
    database.transactAs(user) {
      // One at a time for each user, or several requests at once would each find room for themselves
      val _ =
        sql"SELECT 1 FROM (SELECT pg_advisory_xact_lock(hashtextextended('push_subscriptions:' || $user, 0))) AS l"
          .query[Int]
          .run()
      val others =
        sql"""SELECT count(*)::int4 FROM notification.push_subscriptions
              WHERE user_id = $user AND endpoint <> ${newPushSubscription.endpoint}"""
          .query[Int]
          .run()
          .sum
      if (others >= MaxPushSubscriptions) None
      else {
        // Not an update: what still waits to be sent to them must not go to this user
        val _ =
          sql"SELECT 1 FROM (SELECT notification.release_push_endpoint(${newPushSubscription.endpoint})) AS r"
            .query[Int]
            .run()
        sql"""INSERT INTO notification.push_subscriptions
                (id, user_id, endpoint, public_key, auth_secret, label, vapid_public_key, created_at)
              VALUES (${pushDevice.id}, $user, ${newPushSubscription.endpoint}, ${newPushSubscription.keys.p256dh},
                      ${newPushSubscription.keys.auth}, ${pushDevice.label}, $vapidPublicKey, ${pushDevice.createdAt})
              ON CONFLICT (endpoint) DO UPDATE
              SET public_key = EXCLUDED.public_key, auth_secret = EXCLUDED.auth_secret,
                  label = EXCLUDED.label, vapid_public_key = EXCLUDED.vapid_public_key, rejections = 0
              RETURNING id, label, created_at""".query[PushDevice].run().headOption
      }
    }

  def unsubscribe(user: Subject, pushSubscriptionId: PushSubscriptionId): UIO[Boolean] =
    database.transactAs(user)(
      sql"DELETE FROM notification.push_subscriptions WHERE id = $pushSubscriptionId AND user_id = $user".update
        .run() == 1
    )

}

object NotificationRepository {

  private val CodeLifetime = 30.minutes
  private val CodePause    = 1.minute

  private val MaxCodesPerDay       = 5
  private val MaxCodeTries         = 5
  private val MaxPushSubscriptions = 10

  /**
    * Tells the users what they want to know, and writes to the outbox what has to be sent. In the
    * transaction of the change that it is about, so that neither happens without the other.
    *
    * @return
    *   how many are new
    */
  def add(newNotifications: List[NewNotification], now: Instant)(using DbTx): Int =
    newNotifications.count { newNotification =>
      import newNotification.*
      // Jobs may have collected reminders before deletion was requested. Take the
      // recipient's shared lock in the insert transaction and skip pending deletions.
      val addedNotificationId =
        sql"""WITH wanted AS (
                SELECT coalesce(bool_and(in_app), true) AS in_app, coalesce(bool_and(email), true) AS email
                FROM notification.preferences WHERE user_id = $userId AND kind = $kind
              )
              INSERT INTO notification.notifications
                (id, user_id, kind, title, body, subject_id, deduplication_key, in_app, created_at)
              SELECT uuidv7(), $userId, $kind, $title, $body, $subjectId, $deduplicationKey, in_app, $now
              FROM wanted WHERE (in_app OR email) AND public.begin_personal_write($userId, false)
              ON CONFLICT (user_id, deduplication_key) DO NOTHING
              RETURNING id""".query[NotificationId].run().headOption
      // A statement of its own: the policy of the deliveries looks for the notification, and doesn't find one that the
      // same statement adds
      addedNotificationId.foreach { notificationId =>
        val _ =
          sql"""WITH wanted AS (
                  SELECT coalesce(bool_and(email), true) AS email, coalesce(bool_and(web_push), true) AS web_push
                  FROM notification.preferences WHERE user_id = $userId AND kind = $kind
                )
                INSERT INTO notification.deliveries (notification_id, channel, push_subscription_id, next_attempt_at)
                SELECT $notificationId, 'email', NULL::uuid, $now::timestamptz FROM wanted
                WHERE email AND EXISTS (SELECT 1 FROM notification.email_addresses
                                        WHERE user_id = $userId AND verified_at IS NOT NULL)
                UNION ALL
                SELECT $notificationId, 'web_push', s.id, $now::timestamptz
                FROM wanted, notification.push_subscriptions s
                WHERE wanted.web_push AND s.user_id = $userId""".update.run()
      }
      addedNotificationId.isDefined
    }

  val layer: URLayer[UserDatabase, NotificationRepository] =
    ZLayer.derive[NotificationRepository]

}
