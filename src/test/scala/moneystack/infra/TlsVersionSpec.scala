package moneystack.infra

import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.http.Client
import zio.test.*

import resourceserver.infra.HttpClient
import resourceserver.model.{ByteLimit, HttpsUrl, NonNegativeDuration}
import resourceserver.testkit.TestHttpsServer
import resourceserver.testkit.TestHttpsServer.Answer

/**
  * That calls to other servers use TLS 1.3 only, with the Java option that build.sbt and the
  * Dockerfile both set.
  */
object TlsVersionSpec extends ZIOSpecDefault {

  def spec = suite("TLS version of calls to other servers")(
    test("TLS 1.3 is accepted") {
      for {
        response <- call("TLSv1.3")
      } yield assertTrue(response.status == 200)
    },
    test("a server that only has TLS 1.2 is refused") {
      for {
        failure <- call("TLSv1.2").flip
      } yield assertTrue(
        failure match {
          case HttpClient.Failure.TransportError(_) => true
          case _                                    => false
        }
      )
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.silentLogging

  private def call(protocol: String) =
    for {
      testHttpsServer <-
        TestHttpsServer.start(protocols = List(protocol))(_ => Some(Answer(200, "{}")))
      client    <- HttpClient.verifying(testHttpsServer.trust).build
      httpClient = HttpClient(client.get[Client], NonNegativeDuration(5, SECONDS), ByteLimit(1000))
      response  <- httpClient.get(HttpsUrl.assume(testHttpsServer.url("/")))
    } yield response

}
