package moneystack.client.resend

import java.util.concurrent.TimeUnit.SECONDS
import java.util.UUID

import zio.*
import zio.http.{Body, Client, Headers}
import zio.json.{DeriveJsonEncoder, EncoderOps, JsonEncoder}

import moneystack.model.Email
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}

/**
  * Sends emails through Resend.
  *
  * @param from
  *   an address of a domain that was verified there
  * @param address
  *   where the service is; only tests use another
  */
final class ResendClient(
    httpClient: CommonHttpClient,
    apiKey: Config.Secret,
    from: Email,
    address: HttpsUrl = ResendClient.Address
) {

  import ResendClient.*

  /**
    * @param id
    *   an email with the same one is only sent once within 24 hours
    */
  def send(to: Email, subject: String, text: String, id: UUID): IO[Failure, Unit] =
    httpClient
      .post(
        HttpsUrl.assume(s"$address/emails"),
        Body.fromString(EmailMessage(from, List(to), subject, text).toJson),
        Headers(
          "Authorization"   -> s"Bearer ${apiKey.stringValue}",
          "Content-Type"    -> "application/json",
          "Idempotency-Key" -> id.toString
        )
      )
      .mapError(Failure.Unreachable(_))
      .flatMap(_.status match {
        case status if status >= 200 && status < 300 => ZIO.unit
        // The address, or the text
        case 400 | 422 => ZIO.fail(Failure.Rejected)
        case status    => ZIO.fail(Failure.Temporary(status))
      })

}

object ResendClient {

  enum Failure derives CanEqual {

    case Rejected

    /**
      * Too many emails, a mistake of theirs, or a wrong key, which somebody will correct.
      */
    case Temporary(status: Int)
    case Unreachable(cause: CommonHttpClient.Failure)

  }

  private final case class EmailMessage(
      from: String,
      to: List[String],
      subject: String,
      text: String
  )

  private given JsonEncoder[EmailMessage] = DeriveJsonEncoder.gen[EmailMessage]

  private val Address: HttpsUrl = HttpsUrl("https://api.resend.com")

  private val Timeout  = PositiveDuration(10, SECONDS)
  private val MaxBytes = ByteLimit(16 * 1024)

  /**
    * @param client
    *   from [[CommonHttpClient.verifying]]
    */
  def withLimits(client: Client, apiKey: Config.Secret, from: Email): ResendClient =
    ResendClient(CommonHttpClient(client, Timeout, MaxBytes), apiKey, from)

}
