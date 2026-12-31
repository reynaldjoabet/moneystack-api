package moneystack.http.request

import java.time.{LocalDate, ZoneOffset}
import java.util.UUID

import scala.util.Try

import zio.*
import zio.http.{Request, Response}

import moneystack.model.money.DecimalText
import moneystack.model.InputLimits
import resourceserver.http.error.ApiError

/**
  * Reads the query parameters of the features. A wrong one is refused with 400, which is why the
  * error is a response already.
  */
object QueryReader {

  // What a list answers unless asked otherwise, and at most
  private val DefaultLimit = 100
  private val MaxLimit     = 500

  /**
    * None when the parameter is not there.
    */
  def optional[A](request: Request, name: String)(
      parse: String => Either[String, A]
  ): IO[Response, Option[A]] =
    request.url.queryParams.getAll(name).headOption match {
      case None       => ZIO.none
      case Some(text) => orBadRequest(InputLimits.text(text).flatMap(parse)).map(Some(_))
    }

  def withDefault[A](request: Request, name: String, default: => A)(
      parse: String => Either[String, A]
  ): IO[Response, A] = optional(request, name)(parse).map(_.getOrElse(default))

  /**
    * Every value of a parameter that can be repeated, as in `?account=a&account=b`.
    */
  def repeated[A](request: Request, name: String)(
      parse: String => Either[String, A]
  ): IO[Response, List[A]] =
    ZIO.foreach(request.url.queryParams.getAll(name).toList)(text =>
      orBadRequest(InputLimits.text(text).flatMap(parse))
    )

  def badRequest(problem: String): Response = ApiError.BadRequest(problem).response

  def orBadRequest[A](value: Either[String, A]): IO[Response, A] =
    ZIO.fromEither(value).mapError(badRequest)

  def text(value: String): Either[String, String] = Right(value)

  def textUpTo(length: Int)(value: String): Either[String, String] =
    Either.cond(value.length <= length, value, s"a text has more than $length characters")

  def int(value: String): Either[String, Int] =
    value.toIntOption.toRight(s"invalid number: $value")

  def long(value: String): Either[String, Long] =
    value.toLongOption.toRight(s"invalid number: $value")

  def boolean(value: String): Either[String, Boolean] =
    value.toBooleanOption.toRight(s"invalid boolean: $value")

  def date(value: String): Either[String, LocalDate] =
    Try(LocalDate.parse(value)).toOption
      .toRight(s"invalid date: $value (expected YYYY-MM-DD)")
      .flatMap(InputLimits.date)

  /**
    * A number in plain or scientific notation, in the range of [[DecimalText]].
    */
  def decimal(value: String): Either[String, BigDecimal] =
    DecimalText.parse(value).toRight(s"not a number: $value")

  def uuid[A](what: String, wrap: UUID => A)(value: String): Either[String, A] =
    Try(UUID.fromString(value)).toOption.map(wrap).toRight(s"invalid $what: $value")

  val today: UIO[LocalDate] = Clock.instant.map(LocalDate.ofInstant(_, ZoneOffset.UTC))

  /**
    * `from` and `to`: from the start of the year until today, unless given. At most 100 years,
    * because some answers are calculated for each day.
    */
  def period(request: Request): IO[Response, (LocalDate, LocalDate)] =
    for {
      now  <- today
      from <- withDefault(request, "from", now.withDayOfYear(1))(date)
      to   <- withDefault(request, "to", now)(date)
      _    <-
        ZIO
          .fail(badRequest("the period is longer than 100 years"))
          .when(from.plusYears(100).isBefore(to))
    } yield (from, to)

  /**
    * `asOf`: today, unless given.
    */
  def asOf(request: Request): IO[Response, LocalDate] =
    today.flatMap(now => withDefault(request, "asOf", now)(date))

  def limit(request: Request): IO[Response, Int] =
    withDefault(request, "limit", DefaultLimit)(int).map(_.max(1).min(MaxLimit))

}
