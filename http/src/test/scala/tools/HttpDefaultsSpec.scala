package tools

import java.io.IOException

import clients.tools.{FailingHttpFetch, HeaderRecordingFetch, ScriptedByMethodHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The words and names the http module's small types commit to: what a default method refuses with, what a pool's
 *  misuse says, the JVM option a child process is started with, the legs of the proxy-first chain. */
class HttpDefaultsSpec extends AnyFlatSpec with Matchers {

  "a fetch's default reply" should "ask with the headers it was given" in {
    val fetch = new HeaderRecordingFetch("leaf")
    fetch.getReply("https://a.test/", Map.empty).body shouldBe "leaf"
    fetch.getReply("https://a.test/", Map("X-Tenant" -> "t")).body shouldBe "leaf"
    thePoint {
      fetch.headersSeen shouldBe Seq(Map.empty, Map("X-Tenant" -> "t"))
    }
  }

  it should "ask without headers when it was given none, for a fetch that answers the two asks differently" in {
    val fetch = new HttpFetch {
      def get(url: String): String                                   = "plain"
      override def get(url: String, headers: Map[String, String]): String = "headed"
      def post(url: String, body: String, contentType: String): String = "posted"
    }
    fetch.getReply("https://a.test/", Map.empty).body shouldBe "plain"
    fetch.getReply("https://a.test/", Map("X" -> "y")).body shouldBe "headed"
  }

  "a default POST with headers" should "pass the header-less one through, and refuse headers it cannot send, naming itself and the URL" in {
    val fetch = new ScriptedByMethodHttpFetch(_ => "got", (_, _) => "posted")
    fetch.post("https://a.test/", "b", "text/plain", Map.empty) shouldBe "posted"
    the[UnsupportedOperationException] thrownBy fetch.post("https://a.test/", "b", "text/plain", Map("h" -> "v")) should have message
      "ScriptedByMethodHttpFetch does not send POST headers (url=https://a.test/)"
  }

  "a get-only fetch" should "refuse a POST, naming the URL" in {
    the[UnsupportedOperationException] thrownBy new ScriptedByUrlHttpFetch(_ => "x").post("https://a.test/p", "b", "text/plain") should have message
      "GetOnlyHttpFetch does not implement post (url=https://a.test/p)"
  }

  "a proxy configuration" should "refuse an empty pool and a port outside it, saying so" in {
    val user     = tools.ProxyUser("u")
    val password = tools.ProxyPassword("p")
    the[IllegalArgumentException] thrownBy ProxyConfig("h.test", Nil, user, password) should have message
      "requirement failed: ProxyConfig needs at least one port"
    val pool = ProxyConfig("h.test", Seq(10001, 10002), user, password)
    pool.port shouldBe 10001
    pool.pinnedTo(10002).port shouldBe 10002
    thePoint {
      the[IllegalArgumentException] thrownBy pool.pinnedTo(7) should have message
        "requirement failed: port 7 is not one of the pool ports List(10001, 10002)"
    }
  }

  "the tunnel authentication policy" should "be the JDK's property, as an option a child JVM can start with" in {
    ProxyTunnelAuthentication.Property shouldBe "jdk.http.auth.tunneling.disabledSchemes"
    ProxyTunnelAuthentication.BasicRefused.jvmOption shouldBe "-Djdk.http.auth.tunneling.disabledSchemes=Basic"
    thePoint {
      ProxyTunnelAuthentication.BasicAllowed.jvmOption shouldBe "-Djdk.http.auth.tunneling.disabledSchemes="
    }
  }

  "the proxy-first chain" should "name its legs proxy, then fallback, in the failure of a call both failed" in {
    ProxyChain.ProxyLeg shouldBe "proxy"
    val failing = new FailingHttpFetch((_, _) => new IOException("down"))
    val chain   = ProxyChain.proxyPrimary(IndexedSeq(failing), failing, java.time.Clock.fixed(java.time.Instant.EPOCH, java.time.ZoneOffset.UTC), _root_.tools.SpecStopwatch.Frozen)
    thePoint {
      (the[AllBackendsFailedException] thrownBy chain.get(s"https://chain-legs-${java.util.UUID.randomUUID()}.test/")).failedLegs shouldBe List("proxy", "fallback")
    }
  }
}
