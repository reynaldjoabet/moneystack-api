package moneystack.service.notification

import java.util.concurrent.TimeUnit.SECONDS
import java.util.UUID

import zio.*
import zio.http.{Client, ClientSSLConfig}
import zio.test.*

import moneystack.http.PublicHttpClient
import moneystack.model.notification.*
import moneystack.model.text.Email
import moneystack.resend.ResendClient
import moneystack.testkit.TestPushKeys
import moneystack.webpush.WebPushClient
import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, PositiveDuration}
import resourceserver.testkit.TestHttpsServer
import resourceserver.testkit.TestHttpsServer.{Answer, Received}

/**
  * What is sent to Resend and to push services, and what is made of their answers.
  */
object NotificationClientSpec extends ZIOSpecDefault {

  private final case class Connection(
      httpClient: CommonHttpClient,
      server: TestHttpsServer,
      received: java.util.concurrent.ConcurrentLinkedQueue[Received]
  ) {
    def first: Received = received.element
  }

  private def connected(
      status: Int,
      verifying: ClientSSLConfig => TaskLayer[Client] = CommonHttpClient.verifying(_)
  ) =
    for {
      received        <- ZIO.succeed(java.util.concurrent.ConcurrentLinkedQueue[Received]())
      testHttpsServer <- TestHttpsServer.start() { got =>
                           val _ = received.add(got)
                           Some(Answer(status, "{}"))
                         }
      client <- verifying(testHttpsServer.trust).build
    } yield Connection(
      CommonHttpClient(client.get[Client], PositiveDuration(5, SECONDS), ByteLimit(1000)),
      testHttpsServer,
      received
    )

  private val id = UUID.randomUUID()

  private def email(connection: Connection) =
    ResendClient(
      connection.httpClient,
      Config.Secret("re_secret"),
      Email("us@example.com"),
      HttpsUrl.assume(connection.server.url(""))
    ).send(Email("anna@example.com"), "Subject \"x\"", "Text\nline", id)

  private def push(connection: Connection) =
    WebPushClient(connection.httpClient, TestPushKeys.vapidKeys).send(
      TestPushKeys.pushTarget(connection.server.url("/push/a?b=c")),
      "secret text".getBytes,
      NotificationId(id)
    )

  def spec = suite("Clients that send notifications")(
    test("an email goes to Resend with the key in a header and an id that prevents a second one") {
      for {
        connection <- connected(200)
        _          <- email(connection)
        got         = connection.first
      } yield assertTrue(
        got.method == "POST",
        got.path == "/emails",
        got.headers.get("authorization").contains("Bearer re_secret"),
        got.headers.get("idempotency-key").contains(id.toString),
        got.body ==
          """{"from":"us@example.com","to":["anna@example.com"],"subject":"Subject \"x\"","text":"Text\nline"}"""
      )
    },
    test("a wrong address is not tried again, anything else is") {
      ZIO
        .foreach(List(400, 422, 401, 429, 500))(status =>
          connected(status).flatMap(email(_).flip).map(status -> _)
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
    },
    test("a push message is encrypted, signed, and replaces itself when it is sent again") {
      for {
        connection <- connected(201)
        _          <- push(connection)
        got         = connection.first
      } yield assertTrue(
        got.method == "POST",
        got.path == "/push/a",
        got.query == "b=c",
        got.headers.get("authorization").exists(_.startsWith("vapid t=")),
        got.headers.get("content-encoding").contains("aes128gcm"),
        got.headers.get("ttl").contains("86400"),
        got.headers.get("topic").contains(id.toString.replace("-", "")),
        !got.body.contains("secret")
      )
    },
    test("what a push service answers says whether the browser is gone") {
      ZIO
        .foreach(List(404, 410, 400, 403, 413, 429, 503))(status =>
          connected(status).flatMap(push(_).flip).map(_.toString)
        )
        .map(failures =>
          assertTrue(
            failures == List(
              "Gone",
              "Gone",
              "Rejected",
              "OurMistake(403)",
              "OurMistake(413)",
              "Temporary(429)",
              "Temporary(503)"
            )
          )
        )
    },
    test("with the client of the worker, nothing is sent to an address in our network") {
      for {
        connection <- connected(201, PublicHttpClient.verifying(_))
        failure    <- push(connection).flip
      } yield assertTrue(
        failure.toString.startsWith("Unreachable"),
        connection.received.isEmpty
      )
    }
  ) @@ TestAspect.withLiveClock

}
