package moneystack.http.routes

import java.sql.SQLException
import java.util.concurrent.TimeoutException

import zio.*
import zio.http.{Request, Response, Status}

import moneystack.http.request.JsonBodyReader
import moneystack.http.request.QueryReader
import moneystack.http.request.RequestDecoder
import moneystack.http.response.JsonResponse
import moneystack.http.response.ResponseEncoder
import moneystack.model.InputLimits
import resourceserver.http.error.{ApiError, ApiErrorMetrics}
import resourceserver.model.jose.Subject
import resourceserver.model.token.AccessTokenClaims

/**
  * Shared operations for ZIO HTTP handlers. They read request bodies, encode JSON responses and map
  * feature errors to HTTP responses using [[toApiError]].
  *
  * The user always comes from the token here, so a route cannot take it from the address or the
  * body by mistake.
  */
final class HandlerSupport[E](toApiError: E => ApiError) {

  import HandlerSupport.*

  def withUser(
      work: Subject => IO[Response, Response]
  ): ZIO[AccessTokenClaims, Response, Response] =
    ZIO.serviceWithZIO[AccessTokenClaims](claims =>
      handleOverflow(handleConflict(handleTimeout(work(claims.sub))))
    )

  /**
    * Each amount in a request can be allowed while their product or sum is too large for a `Long`,
    * such as a quantity times a price. The caller gets a 400 and not a 500. The cause is logged,
    * because it can also be a mistake in our calculation.
    */
  private def handleOverflow(work: IO[Response, Response]): IO[Response, Response] =
    work.catchSomeCause {
      case cause if cause.defects.exists(isOverflow) =>
        ZIO.logWarningCause("A calculated amount is too large", cause) *>
          ZIO.fail(ApiError.BadRequest("An amount is too large to calculate with").response)
    }

  /**
    * Java has one exception for everything that goes wrong in a calculation, also for a division by
    * zero, which is a bug of ours. Only its message says which one it is.
    */
  private def isOverflow(defect: Throwable): Boolean =
    causeChain(defect).exists {
      case error: ArithmeticException =>
        Option(error.getMessage).exists(_.toLowerCase.contains("overflow"))
      case _ => false
    } || hasSqlState(defect, Set(NumberOutOfRange))

  /**
    * Two requests at the same moment that make the same thing, or one that deletes what the other
    * uses. The check before found nothing wrong, and the database refuses the second one. It is no
    * mistake of ours, so nobody has to be woken up for it, but the cause is logged.
    */
  private def handleConflict(work: IO[Response, Response]): IO[Response, Response] =
    work.catchSomeCause {
      case cause if cause.defects.exists(hasSqlState(_, Collisions)) =>
        ZIO.logWarningCause("Two requests changed the same thing", cause) *>
          ZIO.fail(
            ApiError.Conflict("Something else changed this at the same moment. Try again").response
          )
    }

  /**
    * What takes the database too long, because of how much it is or because the database is busy.
    */
  private def handleTimeout(work: IO[Response, Response]): IO[Response, Response] =
    work.catchSomeCause {
      case cause if cause.defects.exists(isTimeout) =>
        ZIO.logWarningCause("The database took too long", cause) *>
          ApiErrorMetrics.count(ApiError.TimedOut) *>
          ZIO.fail(ApiError.TimedOut.response)
    }

  private def isTimeout(defect: Throwable): Boolean =
    causeChain(defect).exists {
      case _: TimeoutException => true
      case _                   => false
    } || hasSqlState(defect, Set(QueryCanceled))

  private def hasSqlState(defect: Throwable, states: Set[String]): Boolean =
    causeChain(defect)
      .collect { case error: SQLException => Option(error.getSQLState) }
      .flatten
      .exists(states)

  private def causeChain(defect: Throwable): List[Throwable] =
    Iterator
      .iterate(Option(defect))(_.flatMap(cause => Option(cause.getCause)))
      .takeWhile(_.isDefined)
      .take(10)
      .flatten
      .toList

  def toResponse[A: ResponseEncoder](
      work: IO[E, A],
      status: Status = Status.Ok
  ): IO[Response, Response] =
    work.mapBoth(errorResponse, JsonResponse.withStatus(status, _))

  def respond[A: ResponseEncoder](
      work: Subject => IO[E, A]
  ): ZIO[AccessTokenClaims, Response, Response] =
    withUser(user => toResponse(work(user)))

  /**
    * Decode the JSON body before passing it and the authenticated user to the handler.
    */
  def withJsonBody[B: RequestDecoder, A: ResponseEncoder](
      request: Request,
      status: Status = Status.Ok
  )(
      work: (Subject, B) => IO[E, A]
  ): ZIO[AccessTokenClaims, Response, Response] =
    withUser(user =>
      JsonBodyReader.read[B](request).flatMap(body => toResponse(work(user, body), status))
    )

  def noContent(work: Subject => IO[E, Unit]): ZIO[AccessTokenClaims, Response, Response] =
    withUser(user => work(user).mapBoth(errorResponse, _ => Response.status(Status.NoContent)))

  /**
    * For a result that was only calculated.
    */
  def fromEither[A: ResponseEncoder](result: Either[E, A]): Response =
    result.fold(errorResponse, JsonResponse.ok(_))

  def orNotFound[A: ResponseEncoder](found: Option[A]): Response =
    found.fold(ApiError.RouteNotFound.response)(JsonResponse.ok(_))

  /**
    * The body as text, such as a CSV file.
    */
  def readTextBody(request: Request): IO[Response, String] =
    request.body.asString
      .mapError(_ => ApiError.BadRequest("The body could not be read").response)
      .flatMap(body => QueryReader.orBadRequest(InputLimits.text(body)))

  def errorResponse(error: E): Response = toApiError(error).response

}

object HandlerSupport {

  // The code of PostgreSQL for a number that does not fit its type
  private val NumberOutOfRange = "22003"

  // Unique violation, foreign key violation, serialization failure, and deadlock detected
  private val Collisions = Set("23505", "23503", "40001", "40P01")

  // For a statement that was ended by statement_timeout
  private val QueryCanceled = "57014"

}
