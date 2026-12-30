package moneystack.client.resend

import java.util.UUID

import zio.*
import zio.test.*

import moneystack.model.Email
import moneystack.testkit.RecordingHttpsServer
import resourceserver.model.HttpsUrl

/**
  * What is sent to Resend, and what is made of its answers.
  */
object ResendClientSpec extends ZIOSpecDefault {

  private val idempotencyKey = UUID.randomUUID()

  private def email(recordingHttpsServer: RecordingHttpsServer) =
    ResendClient(
      recordingHttpsServer.httpClient,
      Config.Secret("re_secret"),
      Email("us@example.com"),
      HttpsUrl.assume(recordingHttpsServer.server.url(""))
    ).send(Email("anna@example.com"), "Subject \"x\"", "Text\nline", idempotencyKey)

  def spec = suite("ResendClient")(
    test("an email goes to Resend with the key in a header and an id that prevents a second one") {
      for {
        recordingHttpsServer <- RecordingHttpsServer.start(200)
        _                    <- email(recordingHttpsServer)
        got                   = recordingHttpsServer.first
      } yield assertTrue(
        got.method == "POST",
        got.path == "/emails",
        got.headers.get("authorization").contains("Bearer re_secret"),
        got.headers.get("idempotency-key").contains(idempotencyKey.toString),
        got.body ==
          """{"from":"us@example.com","to":["anna@example.com"],"subject":"Subject \"x\"","text":"Text\nline"}"""
      )
    },
    test("a wrong address is not tried again, anything else is") {
      ZIO
        .foreach(List(400, 422, 401, 429, 500))(status =>
          RecordingHttpsServer.start(status).flatMap(email(_).flip).map(status -> _)
        )
        .map(failures =>
          assertTrue(
            failures.map { case (status, failure) => (status, failure.toString) } == List(
              (400, "Rejected"),
              (422, "Rejected"),
              (401, "Temporary(401)"),
              (429, "Temporary(429)"),
              (500, "Temporary(500)")
            )
          )
        )
    }
  ) @@ TestAspect.withLiveClock

}
