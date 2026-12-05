package modules.wiring

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{CircuitOpenException, HostWait, HttpFetch, InMemoryFleetHostPace, MutableClock, PacedHttpFetch}

import java.time.Instant
import scala.concurrent.duration.*

/** How `HttpWiring.pacedWire` meets a full fleet pace (Wikidata: one slot every 500 ms): a process with no task pool
 *  around it waits for its slot; a worker, whose queue task can be deferred, is turned back past the horizon. */
class PacedWireFleetWaitSpec extends AnyFlatSpec with Matchers {

  private val url  = "https://www.wikidata.org/w/api.php?action=wbsearchentities&search=x"
  private val host = "www.wikidata.org"

  private class Setup(waits: Option[HostWait]) {
    val clock = new MutableClock(Instant.parse("2026-12-05T00:00:00Z"))
    var sent  = 0
    val wire  = new HttpFetch {
      override def get(u: String): String = get(u, Map.empty)
      override def get(u: String, headers: Map[String, String]): String = { sent += 1; "{}" }
      def post(u: String, body: String, contentType: String): String = throw new UnsupportedOperationException
    }
    // a backlog of ten slots taken: the next one is five seconds off, past the two-second horizon
    val pace = new InMemoryFleetHostPace
    (1 to 10).foreach(_ => pace.take(host, 500.millis, Duration.Inf, clock.instant()))
    val chain = HttpWiring.pacedWire(wire, new settings.ProcessConfiguration(tools.Env.of()), pace, clock,
      ms => clock.advanceMillis(ms), waits = waits)
  }

  "pacedWire" should "park for a fleet slot past the horizon when no task pool can defer the request" in {
    val s = new Setup(waits = None)
    s.chain.get(url) shouldBe "{}"
    s.sent shouldBe 1
  }

  it should "turn the request back past the horizon when the caller defers (a worker's queue task)" in {
    val s = new Setup(waits = Some(HostWait.deferredPast(PacedHttpFetch.FleetHorizon, _ => ())))
    a[CircuitOpenException] should be thrownBy s.chain.get(url)
    s.sent shouldBe 0
  }
}
