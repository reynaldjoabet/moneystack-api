package moneystack.infra

import java.net.{InetAddress, UnknownHostException}

import zio.*
import zio.http.DnsResolver
import zio.test.*

object PublicAddressesSpec extends ZIOSpecDefault {

  private val public = List(
    "8.8.8.8",
    "9.255.255.255",
    "11.0.0.0",
    "100.63.255.255",
    "100.128.0.0",
    "172.15.255.255",
    "172.32.0.0",
    "198.17.255.255",
    "198.20.0.0",
    "223.255.255.255",
    "2606:4700:4700::1111",
    "2001:4860:4860::8888",
    "64:ff9b::808:808", // 8.8.8.8 through NAT64
    "2002:808:808::1"   // 8.8.8.8 through 6to4
  )

  private val privateNetworks = List(
    "10.0.0.1",
    "172.16.0.1",
    "172.31.255.255",
    "192.168.1.1",
    "fd12:3456::1",
    "64:ff9b::a00:1",
    "::ffff:10.0.0.1"
  )

  private val reserved = List(
    "0.0.0.0",
    "100.100.100.200",
    "127.0.0.1",
    "127.1.2.3",
    "168.63.129.16",
    "169.254.169.254",
    "192.0.0.1",
    "192.0.2.1",
    "198.18.0.1",
    "198.19.255.255",
    "198.51.100.1",
    "203.0.113.1",
    "224.0.0.1",
    "255.255.255.255",
    "::",
    "::1",
    "::ffff:127.0.0.1",
    "::7f00:1",
    "64:ff9b::7f00:1",
    "64:ff9b::a9fe:a9fe",
    "2002:7f00:1::1",
    "2001::1",
    "2001:db8::1",
    "3fff::1",
    "fd00:ec2::254",
    "fe80::1",
    "fec0::1",
    "ff02::1"
  )

  /**
    * Asks for a name that resolves to these addresses.
    */
  private def resolved(addresses: String*): IO[UnknownHostException, Chunk[InetAddress]] =
    PublicHttpClient
      .PublicResolver(new DnsResolver {
        def resolve(
            host: String
        )(implicit trace: Trace): IO[UnknownHostException, Chunk[InetAddress]] =
          ZIO.succeed(Chunk.fromIterable(addresses.map(InetAddress.getByName(_))))
      })
      .resolve("bank.example")

  private def wronglyRefused(addresses: List[String]) =
    ZIO.filterNot(addresses)(resolved(_).isSuccess)

  private def wronglyAllowed(addresses: List[String]) = ZIO.filter(addresses)(resolved(_).isSuccess)

  def spec = suite("PublicAddresses")(
    test("public addresses may be called") {
      wronglyRefused(public).map(found => assertTrue(found.isEmpty))
    },
    test("private networks may not") {
      wronglyAllowed(privateNetworks).map(found => assertTrue(found.isEmpty))
    },
    test("loopback, link-local, metadata and reserved addresses may not") {
      wronglyAllowed(reserved).map(found => assertTrue(found.isEmpty))
    },
    test("one refused address among several refuses the host") {
      resolved("8.8.8.8", "127.0.0.1").isFailure
        .zip(resolved("10.0.0.1", "8.8.8.8").isFailure)
        .zip(resolved().isFailure)
        .map((last, first, empty) => assertTrue(last, first, empty))
    },
    test("the message names the host, not the address") {
      resolved("10.1.2.3").flip.map(refused =>
        assertTrue(
          refused.getMessage.contains("bank.example"),
          !refused.getMessage.contains("10.1.2.3")
        )
      )
    }
  )

}
