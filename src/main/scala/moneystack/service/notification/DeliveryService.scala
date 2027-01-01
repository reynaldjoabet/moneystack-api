package moneystack.service.notification

import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.UUID

import zio.*
import zio.metrics.{Metric, MetricLabel}

import com.github.plokhotnyuk.jsoniter_scala.core.{writeToArray, JsonValueCodec}
import com.github.plokhotnyuk.jsoniter_scala.macros.{CodecMakerConfig, JsonCodecMaker}
import moneystack.client.resend.ResendClient
import moneystack.client.webpush.{VapidKeys, WebPushClient}
import moneystack.model.notification.*
import moneystack.repository.notification.DeliveryRepository
import resourceserver.infra.LogContext

/**
  * Sends what is in the outbox. No connection to the database is held while something is sent.
  *
  * @param resendClient
  *   None when emails are not set up. They then wait, and are given up when they are too old
  * @param webPush
  *   the same for push messages
  */
final class DeliveryService(
    deliveryRepository: DeliveryRepository,
    resendClient: Option[ResendClient],
    webPush: Option[(VapidKeys, WebPushClient)]
) {

  import DeliveryService.*

  /**
    * One round.
    *
    * @return
    *   how many were tried. When there are many, the next round should follow at once
    */
  val deliver: UIO[Int] =
    for {
      now      <- Clock.instant
      dueCodes <- resendClient.fold(ZIO.succeed(Nil))(_ =>
                    deliveryRepository.reserveEmailCodes(BatchSize, now)
                  )
      channels = resendClient.map(_ => NotificationChannel.Email).toList ++
                   webPush.map(_ => NotificationChannel.WebPush)
      dueDeliveries <-
        deliveryRepository.reserve(
          channels,
          webPush.map((vapidKeys, _) => vapidKeys.publicKey),
          BatchSize,
          now
        )
      _ <- ZIO.foreachParDiscard(dueCodes)(sendCode).withParallelism(AtOnce)
      _ <- ZIO.foreachParDiscard(dueDeliveries)(sendNotification).withParallelism(AtOnce)
    } yield dueCodes.size + dueDeliveries.size

  /**
    * Updates Prometheus gauges for pending notification backlog and oldest waiting item.
    */
  val refreshBacklogMetrics: UIO[Unit] =
    Clock.instant.flatMap(deliveryRepository.backlogStats).flatMap { case (pending, oldestAge) =>
      pendingDeliveriesGauge.set(pending.toDouble) *>
        oldestPendingAgeGauge.set(math.max(0.0, oldestAge))
    }

  /**
    * Deletes notifications that are older than 90 days.
    */
  val cleanUp: UIO[Unit] =
    Clock.instant
      .flatMap(now => deliveryRepository.deleteBefore(now.minus(Kept), CleanUpSize))
      .repeatWhile(_ == CleanUpSize)
      .unit

  private def sendCode(dueEmailCode: DueEmailCode): UIO[Unit] =
    ZIO
      .foreach(resendClient)(
        _.send(
          dueEmailCode.email,
          "Your code",
          s"${dueEmailCode.code} is the code to confirm this address. It is valid for 30 minutes.\n\n" +
            "If you did not ask for it, somebody typed in your address by mistake. You can ignore this email.",
          // The same for every try with this code
          UUID.nameUUIDFromBytes(s"${dueEmailCode.userId}:${dueEmailCode.code}".getBytes(UTF_8))
        )
      )
      .either
      .flatMap(result =>
        Clock.instant.flatMap(now =>
          result match {
            case Left(failure) =>
              val willRetry =
                failure != ResendClient.Failure.Rejected && dueEmailCode.attempts < 5
              emailCodeMetric(if (willRetry) "retried" else "failed").increment *>
                ZIO.logWarning("Email code not sent") @@ LogContext.details(
                  "failure" -> failure
                ) *>
                deliveryRepository.recordEmailCode(
                  dueEmailCode,
                  Option.when(willRetry)(now.plusSeconds(30)),
                  now
                )
            case Right(_) =>
              emailCodeMetric("sent").increment *>
                deliveryRepository.recordEmailCode(dueEmailCode, None, now)
          }
        )
      )

  private def sendNotification(dueDelivery: DueDelivery): UIO[Unit] = {
    val sent: IO[Problem, Unit] = dueDelivery.target match {
      case DeliveryTarget.ByEmail(email) =>
        ZIO
          .foreachDiscard(resendClient)(
            _.send(
              email,
              dueDelivery.title,
              dueDelivery.body.getOrElse(dueDelivery.title),
              dueDelivery.id.value
            )
          )
          .mapError(problemOf)
      case DeliveryTarget.ByWebPush(pushTarget) =>
        ZIO
          .foreachDiscard(webPush)((_, webPushClient) =>
            webPushClient.send(pushTarget, message(dueDelivery), dueDelivery.notificationId)
          )
          .foldZIO(
            failure => afterFailedPush(pushTarget, failure) *> ZIO.fail(problemOf(failure)),
            _ => deliveryRepository.recordAccepted(pushTarget)
          )
    }
    val channel = dueDelivery.target match {
      case DeliveryTarget.ByEmail(_)   => "email"
      case DeliveryTarget.ByWebPush(_) => "web_push"
    }
    sent.either.flatMap(result =>
      Clock.instant.flatMap(now =>
        result match {
          case Right(_) =>
            deliveryMetric(channel, "delivered").increment *>
              deliveryRepository.recordDelivered(dueDelivery, now)
          case Left(problem) => recordProblem(dueDelivery, channel, problem, now)
        }
      )
    )
  }

  private def afterFailedPush(pushTarget: PushTarget, failure: WebPushClient.Failure): UIO[Unit] =
    failure match {
      case WebPushClient.Failure.Gone     => deliveryRepository.deletePushSubscription(pushTarget)
      case WebPushClient.Failure.Rejected => deliveryRepository.recordRejection(pushTarget)
      case WebPushClient.Failure.OurMistake(_) | WebPushClient.Failure.Temporary(_) |
          WebPushClient.Failure.Unreachable(_) =>
        ZIO.unit
    }

  private def recordProblem(
      dueDelivery: DueDelivery,
      channel: String,
      problem: Problem,
      now: Instant
  ): UIO[Unit] =
    Waits.lift(dueDelivery.attempts - 1).filter(_ => problem.isTemporary) match {
      case Some(wait) =>
        deliveryMetric(channel, "retried").increment *>
          Random
            .nextDoubleBetween(0.75, 1.25)
            .flatMap(factor =>
              deliveryRepository
                .recordRetry(
                  dueDelivery,
                  problem.text,
                  now.plusMillis((wait.toMillis * factor).toLong)
                )
            )
      case None =>
        deliveryMetric(channel, "failed").increment *>
          ZIO.logWarning("Notification not delivered") @@ LogContext.details(
            "deliveryId" -> dueDelivery.id.value,
            "problem"    -> problem.text,
            "attempts"   -> dueDelivery.attempts
          ) *> deliveryRepository.recordFailed(dueDelivery, problem.text, now)
    }

}

object DeliveryService {

  /**
    * How much one round takes of each kind.
    */
  val BatchSize = 20

  // With 20 in a batch and 10 seconds for each, a round takes a minute at most for the notifications and the codes
  private val AtOnce = 10

  private val Kept        = 90.days
  private val CleanUpSize = 1000

  // One less than DeliveryRepository.MaxAttempts: about a day in all
  private val Waits =
    List(5.seconds, 30.seconds, 2.minutes, 10.minutes, 1.hour, 6.hours, 16.hours)

  private val pendingDeliveriesGauge = Metric.gauge("notification_deliveries_pending")
  private val oldestPendingAgeGauge  = Metric.gauge("notification_oldest_pending_age_seconds")

  private def deliveryMetric(channel: String, outcome: String) =
    Metric
      .counterInt("notification_deliveries_total")
      .tagged(MetricLabel("channel", channel), MetricLabel("outcome", outcome))

  private def emailCodeMetric(outcome: String) =
    Metric
      .counterInt("notification_email_codes_total")
      .tagged(MetricLabel("outcome", outcome))

  private final case class Problem(text: String, isTemporary: Boolean)

  private def problemOf(failure: ResendClient.Failure): Problem = failure match {
    case ResendClient.Failure.Rejected          => Problem("rejected", isTemporary = false)
    case ResendClient.Failure.Temporary(status) => Problem(s"status $status", isTemporary = true)
    case ResendClient.Failure.Unreachable(_)    => Problem("no answer", isTemporary = true)
  }

  private def problemOf(failure: WebPushClient.Failure): Problem = failure match {
    case WebPushClient.Failure.Gone               => Problem("gone", isTemporary = false)
    case WebPushClient.Failure.Rejected           => Problem("rejected", isTemporary = false)
    case WebPushClient.Failure.OurMistake(status) => Problem(s"status $status", isTemporary = true)
    case WebPushClient.Failure.Temporary(status)  => Problem(s"status $status", isTemporary = true)
    case WebPushClient.Failure.Unreachable(_)     => Problem("no answer", isTemporary = true)
  }

  private final case class PushMessage(
      id: String,
      kind: String,
      title: String,
      body: Option[String],
      subjectId: Option[UUID]
  )

  private given JsonValueCodec[PushMessage] = JsonCodecMaker.make[PushMessage](
    CodecMakerConfig.withEncodingOnly(true).withTransientEmpty(false)
  )

  // A title has at most 300 characters and a body 500, so it always fits into a push message
  private def message(dueDelivery: DueDelivery): Array[Byte] =
    writeToArray(
      PushMessage(
        dueDelivery.notificationId.value.toString,
        dueDelivery.kind.key,
        dueDelivery.title,
        dueDelivery.body,
        dueDelivery.subjectId
      )
    )

}
