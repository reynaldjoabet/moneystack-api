package moneystack.client.webpush

import java.util.UUID

import zio.*
import zio.test.*

import moneystack.infra.PublicHttpClient
import moneystack.model.notification.NotificationId
import moneystack.testkit.{RecordingHttpsServer, TestPushKeys}

/**
  * What is sent to push services, and what is made of their answers.
  */
object WebPushClientSpec extends ZIOSpecDefault {

  private val notificationUuid = UUID.randomUUID()

  private def push(recordingHttpsServer: RecordingHttpsServer) =
    WebPushClient(recordingHttpsServer.httpClient, TestPushKeys.vapidKeys).send(
      TestPushKeys.pushTarget(recordingHttpsServer.server.url("/push/a?b=c")),
      "secret text".getBytes,
      NotificationId(notificationUuid)
    )

  def spec = suite("WebPushClient")(
    test("a push message is encrypted, signed, and replaces itself when it is sent again") {
      for {
        recordingHttpsServer <- RecordingHttpsServer.start(201)
        _                    <- push(recordingHttpsServer)
        got                   = recordingHttpsServer.first
      } yield assertTrue(
        got.method == "POST",
        got.path == "/push/a",
        got.query == "b=c",
        got.headers.get("authorization").exists(_.startsWith("vapid t=")),
        got.headers.get("content-encoding").contains("aes128gcm"),
        got.headers.get("ttl").contains("86400"),
        got.headers.get("topic").contains(notificationUuid.toString.replace("-", "")),
        !got.body.contains("secret")
      )
    },
    test("what a push service answers says whether the browser is gone") {
      ZIO
        .foreach(List(404, 410, 400, 403, 413, 429, 503))(status =>
          RecordingHttpsServer.start(status).flatMap(push(_).flip).map(_.toString)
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
        recordingHttpsServer <- RecordingHttpsServer.start(201, PublicHttpClient.verifying(_))
        failure              <- push(recordingHttpsServer).flip
      } yield assertTrue(
        failure.toString.startsWith("Unreachable"),
        recordingHttpsServer.received.isEmpty
      )
    }
  ) @@ TestAspect.withLiveClock

}
