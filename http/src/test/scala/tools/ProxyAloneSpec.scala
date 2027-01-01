package tools

import clients.tools.ScriptedByUrlHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The chain for an origin that refuses the direct route: the residential proxy with nothing behind it, whose failures name the proxy leg. */
class ProxyAloneSpec extends AnyFlatSpec with Matchers {
  private val stopwatch = new Stopwatch(() => 0L)
  private val page      = "https://blocked.example/film"

  "proxyAlone" should "answer through the proxy shard" in {
    val chain = ProxyChain.proxyAlone(IndexedSeq(new ScriptedByUrlHttpFetch(_ => "via proxy")), new MutableClock(AddressFailoverCases.t0), stopwatch)
    chain.get(page) shouldBe "via proxy"
  }

  it should "report a failing proxy as the proxy leg's failure, with no direct route to fall back on" in {
    val chain = ProxyChain.proxyAlone(IndexedSeq(new ScriptedByUrlHttpFetch(_ => throw new java.io.IOException("tunnel 503"))), new MutableClock(AddressFailoverCases.t0), stopwatch)
    val failure = the[AllBackendsFailedException] thrownBy chain.get(page)
    thePoint {
      failure.failedLegs shouldBe Seq(ProxyChain.ProxyLeg)
    }
  }
}
