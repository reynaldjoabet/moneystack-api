package moneystack.testkit

import java.util.concurrent.TimeUnit.SECONDS
import java.util.UUID

import zio.*

import com.nimbusds.jose.jwk.{Curve, JWKSet}
import com.nimbusds.jose.jwk.gen.ECKeyGenerator
import moneystack.config.dpop.{DpopNonceConfig, ProofStoreConfig}
import moneystack.config.introspection.IntrospectionConfig
import moneystack.config.keys.*
import moneystack.config.metrics.MetricsConfig
import moneystack.config.money.MoneyConfig
import moneystack.config.token.*
import moneystack.config.ServerConfig
import moneystack.model.{
  ClientId,
  Environment,
  HostName,
  Issuer,
  Port,
  PositiveDuration,
  PublicUrl,
  RequestLimit
}
import moneystack.model.introspection.ClientSigningKey
import moneystack.model.jose.AudienceMember
import moneystack.model.money.CurrencyCode
import moneystack.testkit.TestCredentials.*
import moneystack.testkit.TestHttpClient.Reply
import moneystack.ResourceServer

/**
  * The whole server, running, and a client of it with a token and a key, that changes what it sends
  * when a test says so.
  */
final class TestResourceServer private (
    val port: Port,
    val metricsPort: Port,
    val authorizationServer: TestAuthorizationServer
) {

  def newToken(
      claims: Map[String, String] => Map[String, String] = identity,
      header: Map[String, String] => Map[String, String] = identity,
      sign: Sign = with256(serverKey)
  ): UIO[String] = Clock.instant.map(now =>
    token(
      header = header,
      claims = all =>
        claims(
          all ++ Map(
            "iat"   -> now.getEpochSecond.toString,
            "exp"   -> (now.getEpochSecond + 300).toString,
            "jti"   -> s"\"${UUID.randomUUID}\"",
            "scope" -> "\"profile:read\""
          )
        ),
      sign = sign
    )
  )

  def newProof(
      token: String,
      nonce: Option[String],
      claims: Map[String, String] => Map[String, String] = identity,
      header: Map[String, String] => Map[String, String] = identity,
      sign: Sign = with256(clientKey)
  ): UIO[String] = Clock.instant.map(now =>
    proof(
      token,
      header = header,
      claims = all =>
        claims(
          (all - "nonce") ++ Map(
            "htu" -> "\"https://api.example/v1/me\"",
            "iat" -> now.getEpochSecond.toString,
            "jti" -> s"\"${UUID.randomUUID}\""
          ) ++ nonce.map(value => "nonce" -> s"\"$value\"")
        ),
      sign = sign
    )
  )

  def get(token: String, proofs: String*): Task[Reply] =
    TestHttpClient.send(
      port,
      "/me",
      ("Authorization" -> s"DPoP $token") :: proofs.toList.map("DPoP" -> _)
    )

  /**
    * Any request, from any user, as a well-behaved client sends it: a token with this scope, a
    * nonce from the server and a proof for this method and address.
    *
    * @param path
    *   may have a query, which is not part of the proof
    */
  def call(
      method: String,
      path: String,
      scope: String,
      body: String = "",
      user: String = "user-1"
  ): Task[Reply] = {
    def proof(token: String, nonce: Option[String]) = newProof(
      token,
      nonce,
      _ ++ Map(
        "htm" -> s"\"$method\"",
        "htu" -> s"\"https://api.example/v1${path.takeWhile(_ != '?')}\""
      )
    )
    def send(token: String, proof: String) = TestHttpClient.send(
      port,
      path,
      List("Authorization" -> s"DPoP $token", "DPoP" -> proof),
      method,
      body
    )
    for {
      token <- newToken(_ ++ Map("scope" -> s"\"$scope\"", "sub" -> s"\"$user\""))
      first <- proof(token, None).flatMap(send(token, _))
      reply <-
        first.headers
          .get("dpop-nonce")
          .fold(ZIO.succeed(first))(nonce => proof(token, Some(nonce)).flatMap(send(token, _)))
    } yield reply
  }

  /**
    * As a client does it: once without a nonce, to get one.
    */
  def nonce(token: String): Task[String] =
    newProof(token, None).flatMap(get(token, _)).map(_.headers.getOrElse("dpop-nonce", ""))

  def getWithNonce(
      token: String,
      claims: Map[String, String] => Map[String, String] = identity
  ): Task[Reply] =
    nonce(token).flatMap(value => newProof(token, Some(value), claims)).flatMap(get(token, _))

}

object TestResourceServer {

  private val apiKey = ECKeyGenerator(Curve.P_256).generate

  def start(
      nonceConfig: DpopNonceConfig = DpopNonceConfig(nonceKey()),
      database: Option[TestDatabase] = None,
      requestLimit: RequestLimit = RequestLimit(50),
      cacheTime: PositiveDuration = PositiveDuration(0, SECONDS)
  ): RIO[Scope, TestResourceServer] =
    for {
      authorization <- TestAuthorizationServer.start(
                         JWKSet(java.util.List.of(serverKey, serverRsaKey)),
                         apiKey
                       )
      store <- database.fold(TestDatabase.scoped())(ZIO.succeed(_))
      config = ServerConfig(
                 HostName("127.0.0.1"),
                 // The system chooses one. One chosen here could be taken before the server has it
                 Port(0),
                 PublicUrl("https://api.example/v1"),
                 requestLimit,
                 PositiveDuration(0, SECONDS),
                 MetricsConfig(HostName("127.0.0.1"), Port(0)),
                 AccessTokenConfig(
                   Issuer("https://as.example"),
                   AudienceMember("https://api.example")
                 ),
                 SigningKeyConfig(authorization.jwksUri),
                 IntrospectionConfig(
                   authorization.introspectionUri,
                   ClientId("api"),
                   valueOf(ClientSigningKey.either(apiKey.toJSONString)),
                   cacheTime = cacheTime
                 ),
                 nonceConfig,
                 ProofStoreConfig.Postgres(store.config),
                 MoneyConfig(CurrencyCode.USD),
                 Environment.Production
               )
      listening        <- Promise.make[Nothing, Port]
      metricsListening <- Promise.make[Nothing, Port]
      running          <- ResourceServer
                   .run(
                     config,
                     authorization.trust,
                     listening.succeed(_).unit,
                     metricsListening.succeed(_).unit
                   )
                   .mapError(failure => RuntimeException(failure.toString))
                   .forkScoped
      port <- listening.await.raceFirst(running.join)
      // The metrics are there first
      metricsPort <- metricsListening.await
    } yield new TestResourceServer(port, metricsPort, authorization)

}
