package moneystack.http.routes

import java.sql.SQLException
import java.time.Instant

import zio.*
import zio.test.*

import resourceserver.http.error.ApiError
import resourceserver.model.{ClientId, Issuer}
import resourceserver.model.jose.{Audience, AudienceMember, JwtId, NumericDate, Subject}
import resourceserver.model.token.AccessTokenClaims

object UserRequestHandlerSpec extends ZIOSpecDefault {

  private val claims = AccessTokenClaims(
    iss = Issuer("https://as.example"),
    exp = NumericDate(Instant.ofEpochSecond(60L)),
    aud = Audience(AudienceMember("https://api.example")),
    sub = Subject("anna"),
    clientId = ClientId("app"),
    iat = NumericDate(Instant.EPOCH),
    jti = JwtId("jti-1")
  )

  private val userRequestHandler = UserRequestHandler[String](ApiError.BadRequest(_))

  def spec = suite("UserRequestHandler")(
    test("maps PostgreSQL deadlocks (40P01) and serialization failures (40001) to 409 Conflict") {
      for {
        deadlock <- userRequestHandler
                      .withUser(_ => ZIO.die(SQLException("deadlock detected", "40P01")))
                      .provideEnvironment(ZEnvironment(claims))
                      .flip
        serialization <-
          userRequestHandler
            .withUser(_ => ZIO.die(SQLException("could not serialize access", "40001")))
            .provideEnvironment(ZEnvironment(claims))
            .flip
      } yield assertTrue(
        deadlock.status.code == 409,
        serialization.status.code == 409
      )
    }
  )

}
