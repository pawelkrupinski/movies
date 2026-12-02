package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant
import scala.collection.mutable
import scala.concurrent.duration._

class ThrottledHttpFetchSpec extends AnyFlatSpec with Matchers {

  private val Tmdb   = "https://api.themoviedb.org/3/search/movie?query=x"
  private val Tmdb2  = "https://api.themoviedb.org/3/movie/42"
  private val Filmweb = "https://www.filmweb.pl/api/v1/film/9"

  /** A delegate that plays back a per-URL queue of outcomes (a thunk that
   *  returns a body or throws). An empty/absent queue yields "default" — so a
   *  spurious retry that drains the queue is visible as a wrong return value. */
  private class ScriptedFetch extends HttpFetch {
    private val script = mutable.Map.empty[String, mutable.Queue[() => String]]
    def queue(url: String, outcomes: (() => String)*): Unit =
      script(url) = mutable.Queue(outcomes*)
    def get(url: String): String =
      script.get(url).filter(_.nonEmpty).map(_.dequeue()()).getOrElse("default")
    def post(url: String, body: String, contentType: String): String = get(url)
  }

  private def http429(retryAfter: Option[FiniteDuration]) =
    () => throw new HttpStatusException(429, "GET", "u", retryAfter)

  private def fixture(maxAttempts: Int = 4) = {
    val delegate = new ScriptedFetch
    val slept    = mutable.ListBuffer.empty[Long]
    val throttle = new ThrottledHttpFetch(
      delegate, maxAttempts = maxAttempts,
      jitterMillis = () => 0, clock = new MutableClock(Instant.EPOCH), hostWait = HostWait.parked(ms => { slept += ms; () }))
    (delegate, throttle, slept)
  }

  "ThrottledHttpFetch" should "retry a 429 and pace the retry by Retry-After" in {
    val (delegate, throttle, slept) = fixture()
    delegate.queue(Tmdb, http429(Some(2.seconds)), () => "ok")

    throttle.get(Tmdb) shouldBe "ok"
    slept should contain (2000L)   // the gate paused ~Retry-After before the retry
  }

  it should "clamp a long Retry-After to the 60s cap so one 429 can't freeze a host for minutes" in {
    // The pause is SHARED per host, so honoring Flicks' 300-600s Retry-After in full
    // froze ALL its scraping for that whole window on every ~0.5%-rate 429. Cap it:
    // a 300s ask parks the host for 60s, not 300s.
    val (delegate, throttle, slept) = fixture()
    delegate.queue(Tmdb, http429(Some(300.seconds)), () => "ok")
    throttle.get(Tmdb) shouldBe "ok"
    slept should contain (60000L)     // clamped to maxPause = 60s, NOT 300000
    slept should not contain (300000L)
  }

  it should "pause a SUBSEQUENT call to the same host while its gate is active" in {
    val (delegate, throttle, slept) = fixture()
    delegate.queue(Tmdb, http429(Some(3.seconds)), () => "ok")
    throttle.get(Tmdb)             // trips the gate (pausedUntil = EPOCH + 3s)
    slept.clear()

    delegate.queue(Tmdb2, () => "ok2")
    throttle.get(Tmdb2) shouldBe "ok2"   // same host (api.themoviedb.org)
    slept should contain (3000L)         // the still-active gate paused this call too
  }

  it should "NOT pause a different host after a 429 on another" in {
    val (delegate, throttle, slept) = fixture()
    delegate.queue(Tmdb, http429(Some(5.seconds)), () => "oka")
    throttle.get(Tmdb)
    slept.clear()

    delegate.queue(Filmweb, () => "okb")
    throttle.get(Filmweb) shouldBe "okb"
    slept shouldBe empty
  }

  // The enrich chain's callers are queue tasks on the pool's few platform threads: a pause past the horizon turns each
  // call back at once, naming when the pause ends, so the task defers to then; the pause still holds for every caller.
  "A deferring caller" should "come back at pausedUntil instead of parking, the pause holding for every caller" in {
    val delegate = new ScriptedFetch
    val slept    = mutable.ListBuffer.empty[Long]
    val clock    = new MutableClock(Instant.EPOCH)
    val throttle = new ThrottledHttpFetch(delegate, jitterMillis = () => 0, clock = clock,
      hostWait = HostWait.deferredPast(2.seconds, ms => { slept += ms; () }))
    delegate.queue(Tmdb, http429(Some(30.seconds)), () => "ok")

    val first = intercept[CircuitOpenException](throttle.get(Tmdb))      // the 429 sets the gate; no retry parks for it
    (first.host, first.openForMs) shouldBe (("api.themoviedb.org", 30000L))
    clock.advanceMillis(10000)
    delegate.queue(Tmdb2, () => "never asked")
    intercept[CircuitOpenException](throttle.get(Tmdb2)).openForMs shouldBe 20000L   // another caller: the same pause
    slept shouldBe empty                                                              // no thread parked

    throttle.get(Filmweb) shouldBe "default"                                          // another host: no pause
    clock.advanceMillis(19000)                                                        // 1 s left: within the horizon
    throttle.get(Tmdb) shouldBe "ok"
    slept.toList shouldBe List(1000L)
    delegate.queue(Tmdb2, () => "asked")
    throttle.get(Tmdb2) shouldBe "asked"                                              // the turned-back call was never sent
  }

  it should "pause the host after a 503 so an overloaded upstream gets back-pressure" in {
    // Odeon's Vista backend (2026-07-28) expressed overload as 503 + 30s timeouts
    // and never once as 429, so the gate never engaged: the pace-report read
    // "100.0% clean, unpaced" while two thirds of calls were failing, and the ONLY
    // regulator left was the circuit breaker flapping open every 60s.
    val (delegate, throttle, slept) = fixture()
    delegate.queue(Tmdb, () => throw new HttpStatusException(503, "GET", Tmdb, None))
    a [HttpStatusException] should be thrownBy throttle.get(Tmdb)   // propagated, not retried
    slept shouldBe empty                                            // the failing call itself doesn't wait

    delegate.queue(Tmdb2, () => "ok")
    throttle.get(Tmdb2) shouldBe "ok"
    slept should contain (5000L)   // ... but the NEXT call to that host stands down
  }

  it should "pause the host after a request timeout" in {
    val (delegate, throttle, slept) = fixture()
    delegate.queue(Tmdb, () => throw new java.net.http.HttpTimeoutException("request timed out"))
    a [java.net.http.HttpTimeoutException] should be thrownBy throttle.get(Tmdb)

    delegate.queue(Tmdb2, () => "ok")
    throttle.get(Tmdb2) shouldBe "ok"
    slept should contain (5000L)
  }

  it should "NOT pause the host on a circuit-breaker fast-fail" in {
    // CircuitOpenException is an IOException, and this decorator sits OUTSIDE the
    // breaker — so without an explicit exemption every fast-fail (which never
    // touched the wire) would feed the gate, double-penalising a host the breaker
    // is already shielding and inflating the throttle rate with phantom failures.
    val (delegate, throttle, slept) = fixture()
    delegate.queue(Tmdb, () => throw new CircuitOpenException("api.themoviedb.org", 59000L))
    a [CircuitOpenException] should be thrownBy throttle.get(Tmdb)

    delegate.queue(Tmdb2, () => "ok")
    throttle.get(Tmdb2) shouldBe "ok"
    slept shouldBe empty
  }

  it should "NOT pause the host on a 500 — a broken request is not an overloaded host" in {
    val (delegate, throttle, slept) = fixture()
    delegate.queue(Tmdb, () => throw new HttpStatusException(500, "GET", Tmdb, None))
    a [HttpStatusException] should be thrownBy throttle.get(Tmdb)

    delegate.queue(Tmdb2, () => "ok")
    throttle.get(Tmdb2) shouldBe "ok"
    slept shouldBe empty
  }

  it should "propagate a non-429 status immediately without retrying" in {
    val (delegate, throttle, _) = fixture()
    delegate.queue(Tmdb, () => throw new HttpStatusException(404, "GET", Tmdb, None))
    a [HttpStatusException] should be thrownBy throttle.get(Tmdb)
    // queue is now empty; a retry would have returned "default" instead of throwing
  }

  it should "exhaust maxAttempts on a persistent 429 then propagate" in {
    val (delegate, throttle, slept) = fixture(maxAttempts = 3)
    delegate.queue(Tmdb, http429(Some(1.second)), http429(Some(1.second)), http429(Some(1.second)))
    a [HttpStatusException] should be thrownBy throttle.get(Tmdb)
    slept.size shouldBe 2   // waits before attempts 2 and 3; attempt 3's 429 propagates
  }

  it should "back off exponentially across a persistent 429, capped at maxPause" in {
    val slept = mutable.ListBuffer.empty[Long]
    val delegate = new ScriptedFetch
    val t = new ThrottledHttpFetch(delegate, maxAttempts = 4, defaultPause = 1.second, maxPause = 3.seconds,
      jitterMillis = () => 0, clock = new MutableClock(Instant.EPOCH), hostWait = HostWait.parked(ms => { slept += ms; () }))
    delegate.queue(Tmdb, http429(None), http429(None), http429(None), () => "ok")
    t.get(Tmdb) shouldBe "ok"
    slept.toList shouldBe List(1000L, 2000L, 3000L)   // 1s, 2s, then 4s clamped to the 3s cap
  }

  // The gate is SHARED per host, and concurrent calls sit at different attempts: one call's first 429 must not cut
  // short the longer pause another call's backoff has grown to, or the backoff never gives the host more room.
  it should "keep a host's longer pause when a later rate limit asks a shorter one" in {
    val slept = mutable.ListBuffer.empty[Long]
    val delegate = new ScriptedFetch
    val t = new ThrottledHttpFetch(delegate, maxAttempts = 4, defaultPause = 1.second, maxPause = 60.seconds,
      jitterMillis = () => 0, clock = new MutableClock(Instant.EPOCH), hostWait = HostWait.parked(ms => { slept += ms; () }))
    delegate.queue(Tmdb, http429(None), http429(None), http429(None), http429(None))
    a [HttpStatusException] should be thrownBy t.get(Tmdb)   // its 4th 429 leaves the host gated 8s
    delegate.queue(Tmdb2, http429(None), () => "ok")
    slept.clear()
    t.get(Tmdb2) shouldBe "ok"
    slept.toList shouldBe List(8000L, 8000L)   // its own first 429 (1s) does not shorten the 8s gate
  }

  it should "retry a 503 that carries Retry-After, paced by it, as the rate limit it is" in {
    val (delegate, throttle, slept) = fixture()
    delegate.queue(Tmdb, () => throw new HttpStatusException(503, "GET", Tmdb, Some(4.seconds)), () => "ok")
    throttle.get(Tmdb) shouldBe "ok"
    slept should contain (4000L)
  }

  // The recording's live leg is a FallbackHttpFetch (direct, then the residential proxy) UNDER this
  // gate. Its all-legs-failed composite hid TMDB's 429, so the gate never paused or retried and the
  // fill drew ~6,000 429s a minute (record-scrape-fixtures.yml).
  it should "pause and retry a 429 that reached it through a FallbackHttpFetch" in {
    val slept    = mutable.ListBuffer.empty[Long]
    val direct   = new ScriptedFetch
    val proxy    = new ScriptedFetch
    val chain    = new FallbackHttpFetch(Seq("direct" -> direct, "proxy" -> proxy), _root_.tools.SpecStopwatch.Frozen,
                                         endsChain = FallbackHttpFetch.OriginAnswered)
    val throttle = new ThrottledHttpFetch(chain, jitterMillis = () => 0, clock = new MutableClock(Instant.EPOCH),
                                          hostWait = HostWait.parked(ms => { slept += ms; () }))
    direct.queue(Tmdb, http429(Some(2.seconds)), () => "ok")
    proxy.queue(Tmdb, () => throw new java.io.IOException("proxy refused"))
    throttle.get(Tmdb) shouldBe "ok"
    slept should contain (2000L)
  }

  it should "use the default pause when the server sends no Retry-After" in {
    val (delegate, _, slept) = fixture()
    val t = new ThrottledHttpFetch(delegate, defaultPause = 7.seconds,
      jitterMillis = () => 0, clock = new MutableClock(Instant.EPOCH), hostWait = HostWait.parked(ms => { slept += ms; () }))
    delegate.queue(Tmdb, http429(None), () => "ok")
    t.get(Tmdb) shouldBe "ok"
    slept should contain (7000L)
  }

  it should "report a host's 429 RATE, not just a bare count, once per summary interval" in {
    // A raw 429 count can't be judged: 3,000 of them is either catastrophic or
    // noise depending on the total, and the per-429 warning never carried one.
    // Tuning the pace empirically needs the denominator, so the summary reports
    // requests, throttles and the clean-rate together.
    val delegate = new ScriptedFetch
    val reports  = mutable.ListBuffer.empty[String]
    val clock    = new MutableClock(Instant.EPOCH)
    val throttle = new ThrottledHttpFetch(
      delegate, maxAttempts = 1, jitterMillis = () => 0,
      clock = clock, hostWait = HostWait.parked(_ => ()),
      summaryInterval = 5.minutes, report = Some(msg => { reports += msg; () }))

    // Three clean calls, then one 429 — 4 requests, 1 throttled = 75% clean.
    throttle.get(Tmdb) shouldBe "default"
    throttle.get(Tmdb) shouldBe "default"
    throttle.get(Tmdb) shouldBe "default"
    delegate.queue(Tmdb, http429(None))
    a [HttpStatusException] should be thrownBy throttle.get(Tmdb)

    withClue("no summary before the interval elapses: ") { reports shouldBe empty }

    clock.setTo(Instant.ofEpochMilli(5.minutes.toMillis))
    throttle.get(Tmdb) shouldBe "default"

    reports should have size 1
    reports.head should include ("api.themoviedb.org")
    reports.head should include ("throttled (429/503/timeout)")
    reports.head should include ("75.0% clean")
  }

  it should "count a 503 in the throttle rate so the pace-report stops reading clean under overload" in {
    // The report is what a pace gets tuned from. Counting only 429 made Odeon's
    // 64%-failing host read "100.0% clean", which is the reading that hid the
    // problem for as long as it did.
    val delegate = new ScriptedFetch
    val reports  = mutable.ListBuffer.empty[String]
    val clock    = new MutableClock(Instant.EPOCH)
    val throttle = new ThrottledHttpFetch(
      delegate, maxAttempts = 1, jitterMillis = () => 0,
      clock = clock, hostWait = HostWait.parked(_ => ()),
      summaryInterval = 5.minutes, report = Some(msg => { reports += msg; () }))

    delegate.queue(Tmdb, () => throw new HttpStatusException(503, "GET", Tmdb, None))
    a [HttpStatusException] should be thrownBy throttle.get(Tmdb)
    clock.setTo(Instant.ofEpochMilli(5.minutes.toMillis))
    throttle.get(Tmdb)

    reports.head should include ("1 throttled")
    reports.head should include ("0.0% clean")
  }

  // Only successes and throttles were counted: a host failing with 500s, resets or a breaker's fast-fail
  // reported a handful of requests "100.0% clean" — the blind spot this report was built to close.
  it should "count every other failure in its denominator and against the clean-rate" in {
    val delegate = new ScriptedFetch
    val reports  = mutable.ListBuffer.empty[String]
    val clock    = new MutableClock(Instant.EPOCH)
    val throttle = new ThrottledHttpFetch(
      delegate, maxAttempts = 1, jitterMillis = () => 0,
      clock = clock, hostWait = HostWait.parked(_ => ()),
      summaryInterval = 5.minutes, report = Some(msg => { reports += msg; () }))

    delegate.queue(Tmdb, () => throw new HttpStatusException(500, "GET", Tmdb, None),
      () => throw new java.io.IOException("connection reset"), () => "ok")
    a [HttpStatusException] should be thrownBy throttle.get(Tmdb)
    a [java.io.IOException] should be thrownBy throttle.get(Tmdb)
    throttle.get(Tmdb) shouldBe "ok"
    clock.setTo(Instant.ofEpochMilli(5.minutes.toMillis))
    throttle.get(Tmdb)

    reports.head should include ("3 requests, 0 throttled (429/503/timeout), 2 failed otherwise, 33.3% clean")
  }

  it should "reset its tally each interval so a recovered host stops reporting failures" in {
    // Otherwise a burst of 429s during tuning would drag the clean-rate down
    // forever and the next pace could never be seen to have worked.
    val delegate = new ScriptedFetch
    val reports  = mutable.ListBuffer.empty[String]
    val clock    = new MutableClock(Instant.EPOCH)
    val throttle = new ThrottledHttpFetch(
      delegate, maxAttempts = 1, jitterMillis = () => 0,
      clock = clock, hostWait = HostWait.parked(_ => ()),
      summaryInterval = 5.minutes, report = Some(msg => { reports += msg; () }))

    delegate.queue(Tmdb, http429(None))
    a [HttpStatusException] should be thrownBy throttle.get(Tmdb)
    clock.setTo(Instant.ofEpochMilli(5.minutes.toMillis))
    throttle.get(Tmdb)                       // flushes window 1 (0% clean)
    clock.setTo(Instant.ofEpochMilli(10.minutes.toMillis))
    throttle.get(Tmdb)                       // flushes window 2 — clean only

    reports should have size 2
    reports(0) should include ("0.0% clean")
    reports(1) should include ("100.0% clean")
  }
}
