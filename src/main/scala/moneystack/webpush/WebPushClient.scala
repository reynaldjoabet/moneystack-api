package moneystack.webpush

import java.net.URI
import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.http.{Body, Client, Headers}

import moneystack.model.notification.{NotificationId, PushTarget}
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}

/**
  * Sends messages to browsers through the push services of their makers (RFC 8030).
  *
  * @param httpClient
  *   must only connect to public addresses, because users say where to send
  */
final class WebPushClient(httpClient: CommonHttpClient, vapidKeys: VapidKeys) {

  import WebPushClient.*

  /**
    * @param message
    *   for the script of our page in the browser
    * @param notificationId
    *   a message that is sent twice replaces the first one while the browser is off
    */
  def send(
      pushTarget: PushTarget,
      message: Array[Byte],
      notificationId: NotificationId
  ): IO[Failure, Unit] =
    for {
      now  <- Clock.instant
      body <- ZIO
                .attempt(WebPushEncryption.encrypt(message, pushTarget))
                .orElseFail(Failure.Gone)
      uri     = URI.create(pushTarget.endpoint)
      answer <- httpClient
                  .post(
                    HttpsUrl.assume(pushTarget.endpoint),
                    Body.fromArray(body),
                    Headers(
                      "Authorization" ->
                        vapidKeys.authorization(s"${uri.getScheme}://${uri.getRawAuthority}", now),
                      "Content-Encoding" -> "aes128gcm",
                      "Content-Type"     -> "application/octet-stream",
                      "TTL"              -> StoredSeconds.toString,
                      "Urgency"          -> "normal",
                      // At most 32 characters, and Apple only takes letters and digits
                      "Topic" -> notificationId.value.toString.replace("-", "")
                    )
                  )
                  .mapError(Failure.Unreachable(_))
      _ <- answer.status match {
             case status if status >= 200 && status < 300 => ZIO.unit
             case 404 | 410                               => ZIO.fail(Failure.Gone)
             case 400                                     => ZIO.fail(Failure.Rejected)
             case status @ (401 | 403 | 413)              => ZIO.fail(Failure.OurMistake(status))
             case status                                  => ZIO.fail(Failure.Temporary(status))
           }
    } yield ()

}

object WebPushClient {

  enum Failure derives CanEqual {

    /**
      * The user turned notifications off in the browser, or its key is none.
      */
    case Gone

    /**
      * The push service doesn't like something about this browser.
      */
    case Rejected

    /**
      * Our signature, our clock or the size of the message: nothing that the user can change.
      */
    case OurMistake(status: Int)
    case Temporary(status: Int)
    case Unreachable(cause: CommonHttpClient.Failure)

  }

  // For a browser that is off
  private val StoredSeconds = 24 * 60 * 60

  private val Timeout  = PositiveDuration(10, SECONDS)
  private val MaxBytes = ByteLimit(16 * 1024)

  /**
    * @param client
    *   from [[CommonHttpClient.verifying]], for public addresses only
    */
  def withLimits(client: Client, vapidKeys: VapidKeys): WebPushClient =
    WebPushClient(CommonHttpClient(client, Timeout, MaxBytes), vapidKeys)

}
