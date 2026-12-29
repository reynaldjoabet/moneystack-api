package moneystack.infra

import java.net.InetAddress

/**
  * Which addresses may be called when a user chose where: those on the public internet. Any other
  * could make this server send requests to itself, to services inside its network, or to the
  * cloud's metadata service (server-side request forgery). The ranges are from the IANA
  * special-purpose address registries (RFC 6890).
  */
object PublicAddresses {

  def contains(address: InetAddress): Boolean = isPublic(bytesOf(address))

  private def isPublic(bytes: Vector[Int]): Boolean = {
    def in(ranges: List[Range]): Boolean = ranges.exists(_.contains(bytes))

    if (bytes.length == 4) !in(BlockedV4)
    // Addresses that carry an IPv4 address are what that address is
    else if (in(Nat64)) isPublic(bytes.takeRight(4))
    else if (in(SixToFour)) isPublic(bytes.slice(2, 6))
    else in(GlobalV6) && !in(BlockedV6)
  }

  private def bytesOf(address: InetAddress): Vector[Int] =
    address.getAddress.toVector.map(_ & 0xff)

  /**
    * The addresses whose first `bits` bits are those of `prefix`.
    */
  private final case class Range(prefix: Vector[Int], bits: Int) {

    def contains(address: Vector[Int]): Boolean =
      address.length == prefix.length && address.zip(prefix).zipWithIndex.forall {
        case ((a, p), i) =>
          val shift = 8 - math.min(8, math.max(0, bits - i * 8))
          (a >> shift) == (p >> shift)
      }

  }

  /**
    * `10.0.0.0/8`. `getByName` does not ask DNS for an IP address, and `ofLiteral` needs Java 22.
    */
  private def range(cidr: String): Range = {
    val (address, bits) = cidr.splitAt(cidr.indexOf('/'))
    Range(bytesOf(InetAddress.getByName(address)), bits.drop(1).toInt)
  }

  private val BlockedV4 = List(
    "0.0.0.0/8",        // this host
    "10.0.0.0/8",       // private
    "100.64.0.0/10",    // shared by carriers; also Alibaba Cloud's metadata service
    "127.0.0.0/8",      // loopback
    "168.63.129.16/32", // Azure's platform service, in a public range
    "169.254.0.0/16",   // link-local; the metadata service of most clouds
    "172.16.0.0/12",    // private
    "192.0.0.0/24",     // protocol assignments
    "192.0.2.0/24",     // documentation
    "192.88.99.0/24",   // 6to4 relays, no longer used
    "192.168.0.0/16",   // private
    "198.18.0.0/15",    // benchmarks
    "198.51.100.0/24",  // documentation
    "203.0.113.0/24",   // documentation
    "224.0.0.0/3"       // multicast, future use and broadcast
  ).map(range)

  /**
    * NAT64, which IPv6-only networks reach IPv4 hosts through. Java itself reads `::ffff:0:0/96` as
    * IPv4.
    */
  private val Nat64 = List("64:ff9b::/96").map(range)

  private val SixToFour = List("2002::/16").map(range)

  /**
    * The only range global unicast addresses are given out from. Everything outside it is refused:
    * loopback, link-local, multicast, and the private `fc00::/7` with AWS's metadata service.
    */
  private val GlobalV6 = List("2000::/3").map(range)

  private val BlockedV6 = List(
    "2001::/23",     // protocol assignments, Teredo among them
    "2001:db8::/32", // documentation
    "3fff::/20"      // documentation
  ).map(range)

}
