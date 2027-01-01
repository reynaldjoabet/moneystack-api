package moneystack.bench

import java.util.concurrent.TimeUnit.SECONDS

import zio.*

import com.nimbusds.jose.jwk.{Curve, JWKSet}
import com.nimbusds.jose.jwk.gen.ECKeyGenerator
import moneystack.config.{MoneyConfig, UsageConfig}
import moneystack.model.money.CurrencyCode
import moneystack.model.StorageUnits
import moneystack.FeatureLayers
import resourceserver.config.dpop.{DpopNonceConfig, ProofStoreConfig}
import resourceserver.config.introspection.IntrospectionConfig
import resourceserver.config.keys.SigningKeyConfig
import resourceserver.config.metrics.MetricsConfig
import resourceserver.config.token.AccessTokenConfig
import resourceserver.config.ServerConfig
import resourceserver.model.*
import resourceserver.model.database.PoolSize
import resourceserver.model.introspection.ClientSigningKey
import resourceserver.model.jose.AudienceMember
import resourceserver.testkit.{TestAuthorizationServer, TestDatabase}
import resourceserver.testkit.TestCredentials.{nonceKey, serverKey, valueOf}
import resourceserver.ResourceServer

/**
  * The whole server, running, for [[bench.LimitsTest]]. In this package, because the application
  * shows its layers and limits to nobody else. `TestApiServer` has more generous limits and checks
  * each answer, which takes time.
  */
final class LimitedServer private (val port: Port, val metricsPort: Port)

object LimitedServer {

  /**
    * With the limits that the application has in production, except the ones that are measured.
    */
  def start(
      testDatabase: TestDatabase,
      poolSize: PoolSize,
      maxConcurrentRequests: ConcurrentRequestLimit,
      introspectionCacheTtl: NonNegativeDuration
  ): RIO[Scope, LimitedServer] = {
    val apiKey = ECKeyGenerator(Curve.P_256).generate
    for {
      authorization <- TestAuthorizationServer.start(JWKSet(serverKey), apiKey)
      serverConfig   = ServerConfig(
                       BindHost("127.0.0.1"),
                       Port(0),
                       PublicUrl("https://api.example/v1"),
                       maxConcurrentRequests,
                       ByteLimit(64 * 1024 * 1024),
                       NonNegativeDuration(0, SECONDS),
                       MetricsConfig(BindHost("127.0.0.1"), Port(0)),
                       AccessTokenConfig(
                         Issuer("https://as.example"),
                         AudienceMember("https://api.example")
                       ),
                       SigningKeyConfig(authorization.jwksUri),
                       IntrospectionConfig(
                         authorization.introspectionUri,
                         ClientId("api"),
                         valueOf(ClientSigningKey.either(apiKey.toJSONString)),
                         cacheTtl = introspectionCacheTtl
                       ),
                       DpopNonceConfig(nonceKey()),
                       ProofStoreConfig.Postgres(
                         testDatabase.config
                           .copy(poolSize = poolSize, callTimeout = NonNegativeDuration(2, SECONDS))
                       ),
                       Environment.Production
                     )
      portReady        <- Promise.make[Nothing, Port]
      metricsPortReady <- Promise.make[Nothing, Port]
      serverFiber      <- ResourceServer
                       .run(
                         serverConfig,
                         FeatureLayers.api(
                           MoneyConfig(CurrencyCode.USD),
                           UsageConfig(
                             ConcurrentRequestLimit(6),
                             StorageUnits(25000L),
                             ConcurrentRequestLimit(8)
                           ),
                           None,
                           None,
                           None,
                           _,
                           None
                         ),
                         authorization.trust,
                         portReady.succeed(_).unit,
                         metricsPortReady.succeed(_).unit
                       )
                       .mapError(failure => RuntimeException(failure.toString))
                       .forkScoped
      port        <- portReady.await.raceFirst(serverFiber.join)
      metricsPort <- metricsPortReady.await
    } yield new LimitedServer(port, metricsPort)
  }

}
