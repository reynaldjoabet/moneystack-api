package moneystack.http

import java.sql.SQLException

import zio.*
import zio.http.{Request, Response, Status}
import zio.json.{JsonDecoder, JsonEncoder}

import moneystack.model.InputLimits
import resourceserver.http.error.ApiError
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims

/**
  * How the routes of a feature answer: they do something for the user of the token, and answer the
  * result as JSON or refuse with what [[failed]] makes of the error.
  *
  * The user always comes from the token here, so a route cannot take it from the address or the
  * body by mistake.
  */
final class RouteSupport[E](failed: E => ApiError) {

  import RouteSupport.{Handled, NumberOutOfRange}

  def authed(work: Subject => IO[Response, Response]): Handled =
    ZIO.serviceWithZIO[AccessTokenClaims](claims => refuseOverflow(work(claims.sub)))

  /**
    * Each number of a request is in range, but a product or a sum of them may not be: a quantity
    * times a price, or all amounts of a report. That is the caller's to correct. The cause is
    * logged, because it could also be a mistake in our calculation.
    */
  private def refuseOverflow(work: IO[Response, Response]): IO[Response, Response] =
    work.catchSomeCause {
      case cause if cause.defects.exists(isOverflow) =>
        ZIO.logWarningCause("A calculated amount is too large", cause) *>
          ZIO.fail(ApiError.Invalid("An amount is too large to calculate with").response)
    }

  private def isOverflow(defect: Throwable): Boolean = defect match {
    case _: ArithmeticException => true
    case error: SQLException    => Option(error.getSQLState).contains(NumberOutOfRange)
    case error                  => Option(error.getCause).exists(isOverflow)
  }

  def reply[A: JsonEncoder](work: IO[E, A], status: Status = Status.Ok): IO[Response, Response] =
    work.mapBoth(refused, JsonBody.respond(status, _))

  def run[A: JsonEncoder](work: Subject => IO[E, A]): Handled = authed(user => reply(work(user)))

  /**
    * The body is read first.
    */
  def withBody[B: JsonDecoder, A: JsonEncoder](request: Request, status: Status = Status.Ok)(
      work: (Subject, B) => IO[E, A]
  ): Handled =
    authed(user => JsonBody.read[B](request).flatMap(body => reply(work(user, body), status)))

  def noContent(work: Subject => IO[E, Unit]): Handled =
    authed(user => work(user).mapBoth(refused, _ => Response.status(Status.NoContent)))

  /**
    * For a result that was only calculated.
    */
  def answer[A: JsonEncoder](result: Either[E, A]): Response =
    result.fold(refused, JsonBody.ok(_))

  def orNotFound[A: JsonEncoder](found: Option[A]): Response =
    found.fold(ApiError.NotFound.response)(JsonBody.ok(_))

  /**
    * The body as text, such as a CSV file.
    */
  def text(request: Request): IO[Response, String] =
    request.body.asString
      .mapError(_ => ApiError.Invalid("The body could not be read").response)
      .flatMap(body => QueryReader.refuseLeft(InputLimits.text(body)))

  def refused(error: E): Response = failed(error).response

}

object RouteSupport {

  // The code of PostgreSQL for a number that does not fit its type
  private val NumberOutOfRange = "22003"

  type Handled = ZIO[AccessTokenClaims, Response, Response]

}
