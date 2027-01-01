package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The IP-literal check [[RedirectGuard]] refuses local redirects by: only a literal is parsed, and a host name is never resolved. */
class LiteralAddressSpec extends AnyFlatSpec with Matchers {
  "IsLocal" should "hold for a loopback, wildcard, link-local or private literal, IPv4 or IPv6" in {
    Seq("127.0.0.1", "0.0.0.0", "169.254.1.1", "10.1.2.3", "192.168.0.9", "::1").foreach(host =>
      withClue(host)(LiteralAddress.IsLocal(host) shouldBe true))
  }

  it should "not hold for a public literal or for a host name, which is never resolved" in {
    LiteralAddress.IsLocal("8.8.8.8") shouldBe false
    LiteralAddress.IsLocal("localhost") shouldBe false
  }

  it should "not hold for something shaped like an address that the JDK cannot parse" in {
    thePoint {
      LiteralAddress.IsLocal("999.999.999.999") shouldBe false
    }
  }
}
