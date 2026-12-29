package tools

import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.net.http.HttpTimeoutException
import java.time.Instant
import ratchets.testsupport.ThePoint.thePoint

/** What a breaker remembers across a restart, over the store double that writes through Mongo's codec
 *  ([[InMemoryUnrecoveredHosts]], which lives with `MongoUnrecoveredHosts` in common). */
class HostCircuitBreakerRestartSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val urlA  = "https://restapi.helios.pl/api/cinema/x/screen/y"
  private val hostA = "restapi.helios.pl"
  private def timeout: String => String = _ => throw new HttpTimeoutException("timed out")

  // A worker restarts on every deploy (62 in the week to 2026-11-16). With the breaker in memory alone each boot forgot
  // every host that was down: its circuit-open series ended until the host failed four more times, so one two-day
  // outage (kinoikar.mok-jar.pl's certificate) paged seven times. A breaker built over what the last one remembered
  // starts each such host half-open: still unrecovered, its first call the probe.
  "a breaker built after a restart" should "start a host the last one saw fail and never answer half-open" in {
    val memory   = new InMemoryUnrecoveredHosts
    val clock    = new MutableClock(Instant.parse("2026-11-12T13:50:00Z"))
    val before   = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(timeout), clock = clock, remembered = memory)
    (1 to 4).foreach(_ => a[HttpTimeoutException] should be thrownBy before.get(urlA))
    memory.load().map(_.host) shouldBe Seq(hostA)
    memory.load().head.lastFailure.value should include("HttpTimeoutException")

    clock.advanceSeconds(180) // the deploy
    val wire  = new RequestLoggingHttpFetch(timeout)
    val after = new HostCircuitBreakerHttpFetch(wire, clock = clock, remembered = memory)
    after.unrecoveredHosts shouldBe Seq(hostA)          // the outage's series carries on through the boot
    a[HttpTimeoutException] should be thrownBy after.get(urlA)
    wire.calls shouldBe 1                                // one probe, not four fresh failures
    a[CircuitOpenException] should be thrownBy after.get(urlA)
    after.unrecoveredHosts shouldBe Seq(hostA)

    clock.advanceSeconds(121)
    wire.respond = _ => "ok"
    thePoint {
      after.get(urlA) shouldBe "ok"
      after.unrecoveredHosts shouldBe empty
      memory.load() shouldBe empty                         // answered: the next boot starts it closed
    }
  }

  it should "let go of a host nothing has seen fail for longer than it remembers" in {
    val memory = new InMemoryUnrecoveredHosts
    val clock  = new MutableClock(Instant.parse("2026-11-12T13:50:00Z"))
    memory.failed(UnrecoveredHosts.Host(hostA, Some("SSLHandshakeException"),
      clock.instant().minusMillis(HostCircuitBreakerHttpFetch.RememberFor.toMillis + 1000)))
    val cb = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(), clock = clock, remembered = memory)
    cb.unrecoveredHosts shouldBe empty
    memory.load() shouldBe empty
  }
}
