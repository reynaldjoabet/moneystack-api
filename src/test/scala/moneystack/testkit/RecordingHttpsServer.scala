package moneystack.testkit

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.TimeUnit.SECONDS

import zio.*
import zio.http.{Client, ClientSSLConfig}

import resourceserver.infra.CommonHttpClient
import resourceserver.model.{ByteLimit, PositiveDuration}
import resourceserver.testkit.TestHttpsServer
import resourceserver.testkit.TestHttpsServer.{Answer, Received}

/**
  * A server that gives every request the same status, and keeps what it received. `httpClient` is a
  * client that trusts it.
  */
final case class RecordingHttpsServer(
    httpClient: CommonHttpClient,
    server: TestHttpsServer,
    received: ConcurrentLinkedQueue[Received]
) {
  def first: Received = received.element
}

object RecordingHttpsServer {

  def start(
      status: Int,
      verifying: ClientSSLConfig => TaskLayer[Client] = CommonHttpClient.verifying(_)
  ): RIO[Scope, RecordingHttpsServer] =
    for {
      received        <- ZIO.succeed(ConcurrentLinkedQueue[Received]())
      testHttpsServer <- TestHttpsServer.start() { got =>
                           val _ = received.add(got)
                           Some(Answer(status, "{}"))
                         }
      client <- verifying(testHttpsServer.trust).build
    } yield RecordingHttpsServer(
      CommonHttpClient(client.get[Client], PositiveDuration(5, SECONDS), ByteLimit(1000)),
      testHttpsServer,
      received
    )

}
