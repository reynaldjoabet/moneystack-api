package moneystack.testkit

import zio.*
import zio.http.*

import resourceserver.http.ApiDefinition

/**
  * Finds answers with a time that PostgreSQL never stored. It keeps microseconds, and the clock of
  * Linux has nanoseconds: an answer made from what was sent to the database, instead of from what
  * `RETURNING` gave back, has another time than the same thing when it is read later.
  */
object NanosecondCheck {

  /**
    * The real time, always with nanoseconds: the clock of macOS has none, so tests there would not
    * see the mistake.
    */
  val clock: Clock = Clock.ClockJava(
    java.time.Clock.offset(
      java.time.Clock.tick(java.time.Clock.systemUTC, java.time.Duration.ofNanos(1000)),
      java.time.Duration.ofNanos(789)
    )
  )

  private val Nanoseconds = """:\d\d\.\d{9}Z""".r

  /**
    * The same API, but an answer in JSON with nanoseconds becomes an error 500 that shows it.
    */
  def refusing(apiDefinition: ApiDefinition): ApiDefinition =
    // Keeps the time limits of the routes, unlike making new ApiRoutes
    apiDefinition.copy(routes = auth => apiDefinition.routes(auth).mapResponses(checked))

  private def checked(response: Response): UIO[Response] =
    if (!response.header(Header.ContentType).exists(_.mediaType.subType == "json"))
      ZIO.succeed(response)
    else
      response.body.asString.orDie.map(body =>
        if (Nanoseconds.findFirstIn(body).isEmpty) response
        else
          Response
            .text(s"This answer has a time with nanoseconds, use RETURNING: $body")
            .status(Status.InternalServerError)
      )

}
