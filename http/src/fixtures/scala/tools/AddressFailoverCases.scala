package tools

import java.net.InetAddress
import java.net.spi.InetAddressResolver.LookupPolicy
import java.time.Instant

/** The two-address host the failover specs share (ES "Ocine Gavarres": one address dropping every connection): built from
 *  bytes, so no lookup and no connection. */
object AddressFailoverCases {
  val t0: Instant                        = Instant.parse("2026-11-15T10:00:00Z")
  val policy: LookupPolicy               = LookupPolicy.of(LookupPolicy.IPV4)
  val dead: InetAddress                  = InetAddress.getByAddress(Array[Byte](91, 126, 240.toByte, 89))
  val live: InetAddress                  = InetAddress.getByAddress(Array[Byte](213.toByte, 97, 37, 173.toByte))
  val third: InetAddress                 = InetAddress.getByAddress(Array[Byte](10, 0, 0, 3))
  val both: String => Seq[InetAddress]   = _ => Seq(dead, live)
}
