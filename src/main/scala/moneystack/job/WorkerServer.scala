package moneystack.job

import java.time.Instant

import zio.*
import zio.http.{handler, Body, Header, Headers, Method, Response, Routes, Server, Status}
import zio.http.netty.NettyConfig
import zio.metrics.connectors.{prometheus, MetricsConfig as PublisherConfig}
import zio.metrics.connectors.prometheus.PrometheusPublisher
import zio.metrics.jvm.DefaultJvmMetrics

import resourceserver.config.metrics.MetricsConfig
import resourceserver.infra.LogContext
import resourceserver.model.Port

/**
  * Serves `GET /metrics` for Prometheus and `GET /health/live` for Kubernetes on background
  * workers. `/health/live` fails with 503 if any registered loop stops completing rounds within its
  * stall threshold, so Kubernetes restarts a hung worker.
  */
object WorkerServer {

  final class Handle private[WorkerServer] (
      val port: Port,
      heartbeats: Ref[Map[String, Instant]]
  ) {

    def beat(loopName: String): UIO[Unit] =
      Clock.instant.flatMap(now => heartbeats.update(_.updated(loopName, now)))

  }

  private val PublishEvery: Duration = 1.second
  private val ContentType            = "text/plain; version=0.0.4; charset=utf-8"

  /**
    * @param loops
    *   each background loop's name and the maximum allowed time without a completed round before
    *   `/health/live` reports 503
    */
  def start(
      config: MetricsConfig,
      loops: Map[String, Duration]
  ): ZIO[Scope, Throwable, Handle] =
    for {
      heartbeats <- Ref.make(Map.empty[String, Instant])
      _          <- DefaultJvmMetrics.liveV2.build
      publisher  <- publisherLayer.build.map(_.get[PrometheusPublisher])
      server     <- serverLayer(config).build
      port       <- Server
                .install(routes(publisher.get, heartbeats, loops))
                .catchAllDefect(ZIO.fail(_))
                .provideEnvironment(server)
      startedAt <- Clock.instant
      _         <- heartbeats.set(loops.keys.map(_ -> startedAt).toMap)
      _         <- ZIO.logInfo("Worker metrics and health server listening") @@ LogContext.details(
             "port" -> port
           )
    } yield new Handle(Port.assume(port), heartbeats)

  private val publisherLayer: ULayer[PrometheusPublisher] =
    ZLayer.make[PrometheusPublisher & Unit](
      ZLayer.succeed(PublisherConfig(PublishEvery)),
      prometheus.publisherLayer,
      prometheus.prometheusLayer
    )

  private def serverLayer(config: MetricsConfig): TaskLayer[Server] =
    (ZLayer.succeed(
      Server.Config.default
        .binding(config.host, config.port)
        .gracefulShutdownTimeout(1.second)
    ) ++ ZLayer.succeed(NettyConfig.defaultWithFastShutdown.maxThreads(1))) >>> Server.customized

  private def routes(
      metrics: UIO[String],
      heartbeats: Ref[Map[String, Instant]],
      loops: Map[String, Duration]
  ): Routes[Any, Response] = Routes(
    Method.GET / "metrics" -> handler(
      metrics.map(text =>
        Response(
          headers = Headers(Header.Custom("Content-Type", ContentType)),
          body = Body.fromString(s"$text\n")
        )
      )
    ),
    Method.GET / "health" / "live" -> handler(
      for {
        now    <- Clock.instant
        latest <- heartbeats.get
        stalled = loops
                    .collect {
                      case (name, maxStall)
                          if latest
                            .get(name)
                            .forall(last =>
                              java.time.Duration.between(last, now).compareTo(maxStall) > 0
                            ) =>
                        name
                    }
                    .toList
                    .sorted
      } yield
        if (stalled.isEmpty) Response.text("ok")
        else
          Response
            .text(s"stalled: ${stalled.mkString(", ")}")
            .status(Status.ServiceUnavailable)
    )
  )

}
