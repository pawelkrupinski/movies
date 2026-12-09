package tools

import java.net.InetAddress

/** The JDK's reading of an IP literal, for [[RedirectGuard]]: whether `host` is a literal address that is loopback,
 *  wildcard, link-local or private. A host NAME is never resolved -- the literal check comes first, so `getByName`
 *  only ever parses and never asks a resolver. A leaf over `InetAddress`: it decides nothing the JDK does not. */
object LiteralAddress {
  val IsLocal: String => Boolean = host =>
    Option.when(host.contains(':') || host.matches("""\d{1,3}(\.\d{1,3}){3}"""))(host)
      .flatMap(literal => try Some(InetAddress.getByName(literal)) catch { case _: java.net.UnknownHostException => None })
      .exists(address => address.isLoopbackAddress || address.isAnyLocalAddress || address.isLinkLocalAddress || address.isSiteLocalAddress)
}
