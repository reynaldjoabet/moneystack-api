package moneystack.http.routes

import java.sql.SQLException
import java.time.Instant
import java.util.concurrent.TimeoutException

import zio.*
import zio.http.{Response, Status}
import zio.test.*

import resourceserver.http.error.ApiError
import resourceserver.model.{ClientId, Issuer}
import resourceserver.model.jose.{Audience, AudienceMember, JwtId, NumericDate, Subject}
import resourceserver.model.token.AccessTokenClaims

object HandlerSupportSpec extends ZIOSpecDefault {

  private val claims = AccessTokenClaims(
    iss = Issuer("https://as.example"),
    exp = NumericDate(Instant.ofEpochSecond(60L)),
    aud = Audience(AudienceMember("https://api.example")),
    sub = Subject("anna"),
    clientId = ClientId("app"),
    iat = NumericDate(Instant.EPOCH),
    jti = JwtId("jti-1")
  )

  private val handlerSupport = HandlerSupport[String](ApiError.BadRequest(_))

  private given CanEqual[Status, Status] = CanEqual.derived

  /**
    * The answer when a route calculates something, which may throw.
    */
  private def answer(calculate: => Any): IO[Response, Response] =
    handlerSupport
      .withUser(_ => ZIO.succeed(calculate).as(Response.ok))
      .provideEnvironment(ZEnvironment(claims))

  def spec = suite("HandlerSupport")(
    test("maps PostgreSQL deadlocks (40P01) and serialization failures (40001) to 409 Conflict") {
      for {
        deadlock <- handlerSupport
                      .withUser(_ => ZIO.die(SQLException("deadlock detected", "40P01")))
                      .provideEnvironment(ZEnvironment(claims))
                      .flip
        serialization <-
          handlerSupport
            .withUser(_ => ZIO.die(SQLException("could not serialize access", "40001")))
            .provideEnvironment(ZEnvironment(claims))
            .flip
      } yield assertTrue(
        deadlock.status.code == 409,
        serialization.status.code == 409
      )
    },
    test("answers 400 when an amount is too large to calculate with") {
      for {
        sum       <- answer(Math.addExact(Long.MaxValue, 1L)).flip
        product   <- answer(Math.multiplyExact(Long.MaxValue, 2L)).flip
        converted <- answer((BigDecimal(Long.MaxValue) * 2).toLongExact).flip
        database  <- answer(throw SQLException("bigint out of range", "22003")).flip
      } yield assertTrue(
        List(sum, product, converted, database).forall(_.status == Status.BadRequest)
      )
    },
    test("doesn't blame the caller for a division by zero or a lost fraction") {
      for {
        whole    <- answer(1L / List.empty[Long].sum).exit
        decimal  <- answer(BigDecimal(1) / BigDecimal(0)).exit
        fraction <- answer(BigDecimal("1.5").toLongExact).exit
      } yield assertTrue(
        whole.is(_.die).isInstanceOf[ArithmeticException],
        decimal.is(_.die).isInstanceOf[ArithmeticException],
        fraction.is(_.die).isInstanceOf[ArithmeticException]
      )
    },
    test("says that it took too long when the database does") {
      for {
        canceled   <- answer(throw SQLException("canceling statement", "57014")).flip
        waited     <- answer(throw TimeoutException("no free connection")).flip
        underneath <- answer(throw RuntimeException(TimeoutException("no free connection"))).flip
      } yield assertTrue(
        List(canceled, waited, underneath).forall(_.status == ApiError.TimedOut.response.status)
      )
    }
  )

}
