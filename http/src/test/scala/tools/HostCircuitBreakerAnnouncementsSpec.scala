package tools

import java.net.http.HttpTimeoutException
import java.time.Instant
import java.util.UUID
import java.util.concurrent.ConcurrentLinkedQueue

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** What a breaker says and keeps as its hosts open, probe, close and come back from a restart. */
class HostCircuitBreakerAnnouncementsSpec extends AnyFlatSpec with Matchers {

  private val log   = ClassLog.of(classOf[HostCircuitBreakerHttpFetch])  // attached before any breaker is built
  private val start = Instant.parse("2026-06-23T00:00:00Z")
  private def timeout: String => String = _ => throw new HttpTimeoutException("timed out")

  private final class Said { private val lines = new ConcurrentLinkedQueue[String](); def add(line: String): Unit = { lines.add(line); () }; def all: List[String] = lines.asScala.toList }

  private def host(label: String) = s"$label-${UUID.randomUUID()}.test"

  "a breaker" should "announce its first opening, the host, its threshold, its last failure and its cooldown" in {
    val said = new Said
    val cb   = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(timeout), failureThreshold = 1, openDuration = 90.seconds,
      clock = new MutableClock(start), report = Some(said.add))
    a[HttpTimeoutException] should be thrownBy cb.get("https://a.test/x")
    said.all shouldBe List("Circuit OPEN for a.test after 1 consecutive failures (last: HttpTimeoutException: timed out) — skipping all calls to it for 90s.")
  }

  it should "announce a failed probe as the host STILL open, for twice the cooldown, and its close once it answers" in {
    val said     = new Said
    val delegate = new RequestLoggingHttpFetch(timeout)
    val clock    = new MutableClock(start)
    val cb       = new HostCircuitBreakerHttpFetch(delegate, failureThreshold = 1, openDuration = 60.seconds, clock = clock, report = Some(said.add))
    a[HttpTimeoutException] should be thrownBy cb.get("https://a.test/x")
    clock.advanceSeconds(60)                                   // the window has run out to the millisecond: the probe is admitted
    a[HttpTimeoutException] should be thrownBy cb.get("https://a.test/x")
    delegate.calls shouldBe 2
    clock.advanceSeconds(120)
    delegate.respond = _ => "ok"
    cb.get("https://a.test/x") shouldBe "ok"
    thePoint {
      said.all shouldBe List(
        "Circuit OPEN for a.test after 1 consecutive failures (last: HttpTimeoutException: timed out) — skipping all calls to it for 60s.",
        "Circuit for a.test STILL open — its half-open probe failed too (last: HttpTimeoutException: timed out); skipping all calls to it for another 120s.",
        "Circuit CLOSED for a.test — its half-open probe succeeded.")
    }
  }

  it should "count only the hosts whose cooldown still runs as open" in {
    val clock = new MutableClock(start)
    val cb    = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(timeout), failureThreshold = 2, openDuration = 60.seconds, clock = clock)
    (1 to 2).foreach(_ => a[HttpTimeoutException] should be thrownBy cb.get("https://open.test/x"))
    a[HttpTimeoutException] should be thrownBy cb.get("https://failing.test/x")
    cb.openHosts shouldBe 1
    cb.unrecoveredHosts shouldBe Seq("open.test")
    clock.advanceSeconds(60)
    cb.openHosts shouldBe 0
    cb.unrecoveredHosts shouldBe Seq("open.test")
  }

  "a breaker built over what a restart remembers" should "keep a host that failed within the memory and let go of one past it, to the millisecond" in {
    val clock    = new MutableClock(start)
    val recorded = new ConcurrentLinkedQueue[String]()
    val memory = new UnrecoveredHosts {
      def load(): Seq[UnrecoveredHosts.Host] = Seq(
        UnrecoveredHosts.Host("fresh.test", Some("Timeout"), start.minusMillis(HostCircuitBreakerHttpFetch.RememberFor.toMillis - 1)),
        UnrecoveredHosts.Host("edge.test", Some("Timeout"), start.minusMillis(HostCircuitBreakerHttpFetch.RememberFor.toMillis)),
        UnrecoveredHosts.Host("stale.test", Some("Timeout"), start.minusMillis(HostCircuitBreakerHttpFetch.RememberFor.toMillis + 1)))
      def failed(h: UnrecoveredHosts.Host): Unit = { recorded.add(s"failed ${h.host}"); () }
      def recovered(h: String): Unit = { recorded.add(s"recovered $h"); () }
    }
    val cb = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(), clock = clock, remembered = memory)
    cb.unrecoveredHosts shouldBe Seq("fresh.test")
    recorded.asScala.toList shouldBe List("recovered edge.test", "recovered stale.test")
  }

  it should "log, and start with none, when what it remembers cannot be read" in {
    val marker = host("unreadable")
    val memory = new UnrecoveredHosts {
      def load(): Seq[UnrecoveredHosts.Host]        = throw new IllegalStateException(marker)
      def failed(h: UnrecoveredHosts.Host): Unit    = ()
      def recovered(h: String): Unit                = ()
    }
    val said = log.addedBy("could not read the hosts left unrecovered") {
      val cb = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(), clock = new MutableClock(start), remembered = memory)
      cb.unrecoveredHosts shouldBe empty
    }
    said shouldBe List("error" -> "breaker: could not read the hosts left unrecovered; starting with none")
  }

  it should "log, and carry on, when it cannot keep a host's state" in {
    val memory = new UnrecoveredHosts {
      def load(): Seq[UnrecoveredHosts.Host]        = Nil
      def failed(h: UnrecoveredHosts.Host): Unit    = throw new IllegalStateException("no database")
      def recovered(h: String): Unit                = ()
    }
    val name = host("unkept")
    val cb   = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(timeout), failureThreshold = 1, clock = new MutableClock(start), remembered = memory)
    val said = log.addedBy("could not keep a host's state") {
      a[HttpTimeoutException] should be thrownBy cb.get(s"https://$name/x")
    }
    cb.unrecoveredHosts shouldBe Seq(name)
    said shouldBe List("error" -> "breaker: could not keep a host's state")
  }

  it should "log a listener that fails, naming the transition and the host, and still serve the request" in {
    val name = host("listener")
    val cb   = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(), clock = new MutableClock(start),
      onTransition = (_, _) => throw new IllegalStateException("listener down"))
    (cb.get(s"https://$name/x") should startWith("body of")) // a success on no breaker: nothing to tell
    val failing = new HostCircuitBreakerHttpFetch(new RequestLoggingHttpFetch(timeout), failureThreshold = 1, clock = new MutableClock(start),
      onTransition = (_, _) => throw new IllegalStateException("listener down"))
    a[HttpTimeoutException] should be thrownBy failing.get(s"https://$name/y")
    log.about(s"breaker listener failed on Opened for $name").map(_._1) shouldBe List("error")
  }
}
