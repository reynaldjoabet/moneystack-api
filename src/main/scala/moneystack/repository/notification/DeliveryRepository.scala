package moneystack.repository.notification

import java.time.Instant
import java.util.UUID

import zio.*

import moneystack.model.notification.*
import moneystack.model.Email
import moneystack.repository.codecs.given
import moneystack.repository.codecs.notification.given
import moneystack.repository.UserDatabase
import com.augustnagro.magnum.*

/**
  * The outbox: what the worker has to send. Two workers never send the same thing at the same
  * moment, but when one breaks off between sending and [[recordDelivered]], it is sent again.
  */
final class DeliveryRepository(database: UserDatabase) {

  import DeliveryRepository.*

  /**
    * The next ones for this worker alone, for [[ReservationTime]]. After that they are due again.
    * Gives up those that were tried too often or are too old.
    *
    * @param channels
    *   those that this worker can send with
    * @param vapidPublicKey
    *   our key. A browser that subscribed with another one takes nothing from us
    */
  def reserve(
      channels: List[NotificationChannel],
      vapidPublicKey: Option[VapidPublicKey],
      limit: Int,
      now: Instant
  ): UIO[List[DueDelivery]] = {
    val channelNames  = channels.map(NotificationChannel.render)
    val reservedUntil = now.plus(ReservationTime)
    val oldest        = now.minus(MaxAge)
    database
      .transactWithoutUser {
        val _ =
          sql"""UPDATE notification.deliveries SET failed_at = $now, last_error = coalesce(last_error, 'too old')
                WHERE id IN (
                  SELECT d.id FROM notification.deliveries d JOIN notification.notifications n ON n.id = d.notification_id
                  WHERE d.delivered_at IS NULL AND d.failed_at IS NULL AND d.next_attempt_at <= $now
                    AND (d.attempts >= $MaxAttempts OR n.created_at < $oldest)
                  ORDER BY d.next_attempt_at LIMIT 1000 FOR UPDATE OF d SKIP LOCKED)""".update.run()
        sql"""WITH due AS (
                SELECT d.id FROM notification.deliveries d
                LEFT JOIN notification.push_subscriptions s ON s.id = d.push_subscription_id
                WHERE d.delivered_at IS NULL AND d.failed_at IS NULL AND d.next_attempt_at <= $now
                  AND d.channel = ANY($channelNames) AND (s.id IS NULL OR s.vapid_public_key = $vapidPublicKey)
                ORDER BY d.next_attempt_at LIMIT $limit FOR UPDATE OF d SKIP LOCKED
              ), reserved AS (
                UPDATE notification.deliveries d SET attempts = d.attempts + 1, next_attempt_at = $reservedUntil
                FROM due WHERE d.id = due.id
                RETURNING d.id, d.attempts, d.notification_id, d.channel, d.push_subscription_id
              )
              SELECT r.id, r.attempts, n.id, n.kind, n.title, n.body, n.subject_id, r.channel, e.email,
                     s.id, s.endpoint, s.public_key, s.auth_secret
              FROM reserved r JOIN notification.notifications n ON n.id = r.notification_id
              LEFT JOIN notification.email_addresses e
                ON r.channel = 'email' AND e.user_id = n.user_id AND e.verified_at IS NOT NULL
              LEFT JOIN notification.push_subscriptions s ON s.id = r.push_subscription_id
              ORDER BY r.id""".query[DeliveryRow].run().toList
      }
      .map(_.map(_.dueDelivery))
      .flatMap(found =>
        // The user has removed the address since then
        recordFailed(found.collect { case Left((id, attempts)) => (id, attempts) }, now)
          .as(found.collect { case Right(dueDelivery) => dueDelivery })
      )
  }

  private def recordFailed(deliveries: List[(DeliveryId, Int)], now: Instant): UIO[Unit] =
    ZIO.foreachDiscard(deliveries)((id, attempts) => recordFailed(id, attempts, "no address", now))

  def recordDelivered(dueDelivery: DueDelivery, now: Instant): UIO[Unit] =
    database
      .connectWithoutUser(
        sql"""UPDATE notification.deliveries SET delivered_at = $now, last_error = NULL
              WHERE id = ${dueDelivery.id} AND attempts = ${dueDelivery.attempts} AND delivered_at IS NULL""".update
          .run()
      )
      .unit

  def recordRetry(dueDelivery: DueDelivery, error: String, nextAttemptAt: Instant): UIO[Unit] =
    database
      .connectWithoutUser(
        sql"""UPDATE notification.deliveries SET next_attempt_at = $nextAttemptAt, last_error = ${error
            .take(200)}
              WHERE id = ${dueDelivery.id} AND attempts = ${dueDelivery.attempts} AND delivered_at IS NULL""".update
          .run()
      )
      .unit

  /**
    * It is not tried again.
    */
  def recordFailed(dueDelivery: DueDelivery, error: String, now: Instant): UIO[Unit] =
    recordFailed(dueDelivery.id, dueDelivery.attempts, error, now)

  private def recordFailed(id: DeliveryId, attempts: Int, error: String, now: Instant): UIO[Unit] =
    database
      .connectWithoutUser(
        sql"""UPDATE notification.deliveries SET failed_at = $now, last_error = ${error.take(200)}
              WHERE id = $id AND attempts = $attempts AND delivered_at IS NULL""".update.run()
      )
      .unit

  /**
    * With everything that waits for it.
    */
  def deletePushSubscription(pushTarget: PushTarget): UIO[Unit] =
    database
      .connectWithoutUser(
        sql"""DELETE FROM notification.push_subscriptions
              WHERE id = ${pushTarget.id} AND public_key = ${pushTarget.publicKey}""".update.run()
      )
      .unit

  /**
    * Deletes the browser after [[MaxRejections]] in a row.
    */
  def recordRejection(pushTarget: PushTarget): UIO[Unit] =
    database.transactWithoutUser {
      val rejections =
        sql"""UPDATE notification.push_subscriptions SET rejections = rejections + 1
              WHERE id = ${pushTarget.id} AND public_key = ${pushTarget.publicKey} RETURNING rejections"""
          .query[Int]
          .run()
      if (rejections.exists(_ >= MaxRejections)) {
        val _ =
          sql"DELETE FROM notification.push_subscriptions WHERE id = ${pushTarget.id}".update.run()
      }
    }

  def recordAccepted(pushTarget: PushTarget): UIO[Unit] =
    database
      .connectWithoutUser(
        sql"""UPDATE notification.push_subscriptions SET rejections = 0
              WHERE id = ${pushTarget.id} AND rejections > 0""".update.run()
      )
      .unit

  // ---- codes for email addresses ----

  /**
    * As [[reserve]].
    */
  def reserveEmailCodes(limit: Int, now: Instant): UIO[List[DueEmailCode]] = {
    val reservedUntil = now.plus(ReservationTime)
    database.connectWithoutUser(
      sql"""WITH due AS (
              SELECT user_id FROM notification.email_addresses
              WHERE code IS NOT NULL AND code_sent_at IS NULL AND next_attempt_at <= $now AND code_expires_at > $now
              ORDER BY next_attempt_at LIMIT $limit FOR UPDATE SKIP LOCKED
            )
            UPDATE notification.email_addresses e SET send_attempts = e.send_attempts + 1, next_attempt_at = $reservedUntil
            FROM due WHERE e.user_id = due.user_id
            RETURNING e.user_id, e.send_attempts, e.email, e.code"""
        .query[DueEmailCode]
        .run()
        .toList
    )
  }

  /**
    * @param nextAttemptAt
    *   None when it was sent, or will not be sent
    */
  def recordEmailCode(
      dueEmailCode: DueEmailCode,
      nextAttemptAt: Option[Instant],
      now: Instant
  ): UIO[Unit] =
    database
      .connectWithoutUser(nextAttemptAt match {
        case Some(at) =>
          sql"""UPDATE notification.email_addresses SET next_attempt_at = $at
                WHERE user_id = ${dueEmailCode.userId} AND code = ${dueEmailCode.code}
                  AND send_attempts = ${dueEmailCode.attempts}""".update.run()
        case None =>
          sql"""UPDATE notification.email_addresses SET code_sent_at = $now
                WHERE user_id = ${dueEmailCode.userId} AND code = ${dueEmailCode.code}
                  AND send_attempts = ${dueEmailCode.attempts}""".update.run()
      })
      .unit

  // ---- observability ----

  /**
    * Pending deliveries and the age in seconds of the oldest one, for Prometheus alerting.
    */
  def backlogStats(now: Instant): UIO[(Long, Double)] =
    database.connectWithoutUser(
      sql"""SELECT count(*)::int8,
                   coalesce(extract(epoch FROM ($now::timestamptz - min(next_attempt_at))), 0.0)::float8
            FROM notification.deliveries
            WHERE delivered_at IS NULL AND failed_at IS NULL AND next_attempt_at <= $now"""
        .query[(Long, Double)]
        .run()
        .headOption
        .getOrElse((0L, 0.0))
    )

  // ---- cleaning up ----

  /**
    * @return
    *   how many were deleted, at most `limit`
    */
  def deleteBefore(before: Instant, limit: Int): UIO[Int] =
    database.connectWithoutUser(
      sql"""DELETE FROM notification.notifications WHERE id IN (
              SELECT id FROM notification.notifications WHERE created_at < $before ORDER BY created_at LIMIT $limit)""".update
        .run()
    )

}

object DeliveryRepository {

  /**
    * How long something belongs to one worker. Longer than all of its tries of one round can take.
    */
  val ReservationTime: Duration = 2.minutes

  val MaxRejections = 10

  /**
    * After that, whatever the last answer was: a worker that breaks off each time records none.
    */
  val MaxAttempts = 8

  /**
    * What is older is not sent any more, such as what waited until emails were set up.
    */
  private val MaxAge = 2.days

  /**
    * A line of [[DeliveryRepository.reserve]], with the values of either channel.
    */
  private final case class DeliveryRow(
      id: DeliveryId,
      attempts: Int,
      notificationId: NotificationId,
      kind: NotificationKind,
      title: String,
      body: Option[String],
      subjectId: Option[UUID],
      channel: NotificationChannel,
      email: Option[Email],
      pushSubscriptionId: Option[PushSubscriptionId],
      endpoint: Option[PushEndpoint],
      publicKey: Option[PushPublicKey],
      authSecret: Option[PushAuthSecret]
  ) derives DbCodec {

    def dueDelivery: Either[(DeliveryId, Int), DueDelivery] = {
      val target = channel match {
        case NotificationChannel.Email   => email.map(DeliveryTarget.ByEmail(_))
        case NotificationChannel.WebPush =>
          for {
            id     <- pushSubscriptionId
            to     <- endpoint
            key    <- publicKey
            secret <- authSecret
          } yield DeliveryTarget.ByWebPush(PushTarget(id, to, key, secret))
      }
      target
        .map(DueDelivery(id, attempts, notificationId, kind, title, body, subjectId, _))
        .toRight(id -> attempts)
    }

  }

}
