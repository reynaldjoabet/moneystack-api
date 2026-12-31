package moneystack.infra

import java.net.{InetAddress, UnknownHostException}

import zio.*
import zio.http.{Client, ClientSSLConfig, ConnectionPoolConfig, DnsResolver}
import zio.http.netty.NettyConfig

/**
  * For addresses that a user can choose, such as their SimpleFIN server or the push service of
  * their browser. It only connects to [[PublicAddresses]]. For addresses from our own configuration
  * there is [[resourceserver.infra.CommonHttpClient.verifying]], which connects to any.
  */
object PublicHttpClient {

  /**
    * Checks certificates too. The settings are those of `CommonHttpClient.verifying`, which takes
    * no other name resolver.
    */
  def verifying(
      trustedCertificates: ClientSSLConfig = ClientSSLConfig.FromSystemTrustStore
  ): TaskLayer[Client] =
    (ZLayer.succeed(
      Client.Config.default
        .ssl(trustedCertificates)
        // Not a minimum of 0, with which closing the client can hang
        .copy(connectionPool = ConnectionPoolConfig.Dynamic(1, 64, 30.seconds))
        .connectionTimeout(5.seconds)
    ) ++ ZLayer.succeed(NettyConfig.defaultWithFastShutdown) ++
      (DnsResolver.default >>> ZLayer.fromFunction(PublicResolver(_)))) >>> Client.live

  /**
    * Checks what a name resolves to and not the name, because anyone can publish one that points to
    * `127.0.0.1`. The client connects to the addresses this returns, so there is no second lookup
    * that could give another answer. It is asked about IP addresses in a URL too.
    */
  private[infra] final class PublicResolver(underlying: DnsResolver) extends DnsResolver {

    // One refused address is enough: which of them a connection would use is not known here
    def resolve(
        host: String
    )(implicit trace: Trace): IO[UnknownHostException, Chunk[InetAddress]] =
      underlying
        .resolve(host)
        .filterOrFail(addresses =>
          addresses.nonEmpty && addresses.forall(PublicAddresses.contains)
        )(
          UnknownHostException(s"$host is not on the public internet, so it is never called")
        )

  }

}
