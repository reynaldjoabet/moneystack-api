package moneystack.job

import zio.*
import zio.http.{Client, Request, URL}
import zio.test.*

import resourceserver.config.metrics.MetricsConfig
import resourceserver.model.{HostName, Port}

object WorkerServerSpec extends ZIOSpecDefault {

  private def get(client: Client, port: Port, path: String) =
    ZIO.scoped {
      for {
        url      <- ZIO.fromEither(URL.decode(s"http://127.0.0.1:$port$path"))
        response <- client(Request.get(url))
        body     <- response.body.asString
      } yield (response.status.code, body)
    }

  def spec = suite("WorkerServer")(
    test("serves metrics and reports live until a loop stalls, then recovers on heartbeat") {
      ZIO.scoped {
        for {
          client <- Client.default.build.map(_.get[Client])
          handle <- WorkerServer.start(
                      MetricsConfig(HostName("127.0.0.1"), Port(0)),
                      Map("sync" -> 400.millis)
                    )
          (liveStatus, liveBody)       <- get(client, handle.port, "/health/live")
          (metricsStatus, metricsBody) <-
            get(client, handle.port, "/metrics")
              .delay(100.millis)
              .repeatUntil((_, body) => body.contains("jvm_"))
          _                            <- handle.beat("sync")
          _                            <- ZIO.sleep(500.millis)
          (stalledStatus, stalledBody) <- get(client, handle.port, "/health/live")
          _                            <- handle.beat("sync")
          (recoveredStatus, _)         <- get(client, handle.port, "/health/live")
        } yield assertTrue(
          liveStatus == 200,
          liveBody == "ok",
          metricsStatus == 200,
          metricsBody.contains("jvm_"),
          stalledStatus == 503,
          stalledBody.contains("sync"),
          recoveredStatus == 200
        )
      }
    }
  ) @@ TestAspect.withLiveClock @@ TestAspect.timeout(30.seconds)

}
