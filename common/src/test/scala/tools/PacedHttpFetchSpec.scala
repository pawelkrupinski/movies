package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant
import scala.collection.mutable
import scala.concurrent.duration._
import tools.ThePoint.thePoint

class PacedHttpFetchSpec extends AnyFlatSpec with Matchers {

  private val Paced    = "https://www.filmstarts.de/_/showtimes/theater-A0416/d-2026-07-18/p-1/"
  private val Paced2   = "https://www.filmstarts.de/kinoprogramm/kino/A0006/"
  private val Unpaced  = "https://api.themoviedb.org/3/movie/42"
  private val FlicksUk = "https://www.flicks.co.uk/cinema/sessions/x/2026-07-31/"
  private val FlicksUs = "https://www.flicks.us/cinema/sessions/x/2026-07-31/"

  private def fixture(interval: Option[FiniteDuration] = Some(250.millis)) = {
    val delegate = new RequestLoggingHttpFetch(_ => "body")
    val slept    = mutable.ListBuffer.empty[Long]
    val clock    = new MutableClock(Instant.EPOCH)   // advanced by hand: pacing is asserted on the recorded sleeps
    val paced    = PacedHttpFetch.perProcess(
      delegate,
      intervalFor = url => if (url.contains("filmstarts.de")) interval else None,
      clock       = clock,
      // Sleeping IS the passage of time here: record it and advance the clock,
      // so a second call sees the state a real sleep would have left behind.
      hostWait       = HostWait.parked(ms => { slept += ms; clock.advanceMillis(ms) })
    )
    (delegate, paced, slept, clock)
  }

  /** Like [[fixture]] but paced by the REAL HostPolicies table, so the Flicks
   *  rows decide the intervals rather than a stub — the wiring under test. */
  private def flicksFixture() = {
    val delegate = new RequestLoggingHttpFetch(_ => "body")
    val slept    = mutable.ListBuffer.empty[Long]
    val clock    = new MutableClock(Instant.EPOCH)   // advanced by hand: pacing is asserted on the recorded sleeps
    val paced    = PacedHttpFetch.perProcess(
      delegate,
      intervalFor = PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace),
      clock       = clock,
      hostWait       = HostWait.parked(ms => { slept += ms; clock.advanceMillis(ms) })
    )
    (delegate, paced, slept, clock)
  }

  "PacedHttpFetch, per process," should "not delay the first call to a paced host" in {
    val (_, paced, slept, _) = fixture()
    paced.get(Paced) shouldBe "body"
    slept shouldBe empty
  }

  it should "space successive calls to a paced host by the configured interval" in {
    val (_, paced, slept, _) = fixture()
    paced.get(Paced)
    paced.get(Paced)
    paced.get(Paced)
    slept shouldBe List(250L, 250L)   // calls 2 and 3 each wait a full interval
  }

  it should "wait for a slot however far off it is, never turning the request back (no horizon)" in {
    val delegate = new RequestLoggingHttpFetch(_ => "body")
    val slept    = mutable.ListBuffer.empty[Long]
    // The clock never moves: every call queues behind the last, an hour of slots deep.
    val paced    = PacedHttpFetch.perProcess(delegate, _ => Some(10.minutes), new MutableClock(Instant.EPOCH),
      hostWait = HostWait.parked(ms => { slept += ms; () }))
    (1 to 7).foreach(_ => paced.get(Paced) shouldBe "body")
    slept.toList shouldBe (1 to 6).map(_ * 10.minutes.toMillis).toList
  }

  it should "turn a slot past a deferring caller's horizon back, untaken, naming when to come" in {
    val delegate = new RequestLoggingHttpFetch(_ => "body")
    val slept    = mutable.ListBuffer.empty[Long]
    val paced    = PacedHttpFetch.perProcess(delegate, _ => Some(1.second), new MutableClock(Instant.EPOCH),
      hostWait = HostWait.deferredPast(2.seconds, ms => { slept += ms; () }))
    (1 to 3).foreach(_ => paced.get(Paced) shouldBe "body")     // slots at 0, +1 s, +2 s: within the horizon
    val back = intercept[CircuitOpenException](paced.get(Paced))
    thePoint {
      back.openForMs shouldBe 3000L
      intercept[CircuitOpenException](paced.get(Paced)).openForMs shouldBe 3000L   // the refused slot was not taken
      slept.toList shouldBe List(1000L, 2000L)
    }
  }

  it should "pace across DIFFERENT paths on the same host" in {
    val (_, paced, slept, _) = fixture()
    paced.get(Paced)
    paced.get(Paced2)                 // same origin, different path
    slept shouldBe List(250L)
  }

  it should "not pace a host with no configured interval" in {
    val (_, paced, slept, _) = fixture()
    paced.get(Unpaced)
    paced.get(Unpaced)
    paced.get(Unpaced)
    slept shouldBe empty
  }

  it should "keep each host's queue independent" in {
    val (_, paced, slept, _) = fixture()
    paced.get(Paced)
    paced.get(Unpaced)                // must not park on filmstarts' slot
    slept shouldBe empty
  }

  it should "not wait when the interval has already elapsed naturally" in {
    val (_, paced, slept, clock) = fixture()
    paced.get(Paced)
    clock.advanceMillis((400.millis).toMillis)         // slower than the pace all by itself
    paced.get(Paced)
    slept shouldBe empty
  }

  it should "still deliver every request it paced" in {
    val (delegate, paced, _, _) = fixture()
    (1 to 5).foreach(_ => paced.get(Paced))
    delegate.calls shouldBe 5         // pacing delays calls, never drops them
  }

  it should "pace getBytes as well as get" in {
    val (_, paced, slept, _) = fixture()
    paced.get(Paced)
    paced.getBytes(Paced)
    slept shouldBe List(250L)
  }

  it should "delegate getAsync unpaced, rather than blocking a pool thread" in {
    // Deliberate hole, documented on the override: pacing here would either park
    // a pool thread or collapse RealHttpFetch's real async path onto the common
    // pool. No production caller uses getAsync; the override logs if one does.
    val (delegate, paced, slept, _) = fixture()
    paced.getAsync(Paced).join() shouldBe "body"
    paced.getAsync(Paced).join() shouldBe "body"
    slept shouldBe empty
    delegate.calls shouldBe 2
  }

  it should "warn that getAsync bypasses the pace for a paced url, and say nothing for an unpaced one" in {
    val (_, paced, _, _) = fixture()
    val warned = LogCapture.thisThread(classOf[PacedHttpFetch].getName)(paced.getAsync(Paced).join())
    warned.map(_.getFormattedMessage) shouldBe Seq(s"getAsync bypasses the pace configured for $Paced — use get to stay paced.")
    LogCapture.thisThread(classOf[PacedHttpFetch].getName)(paced.getAsync(Unpaced).join()) shouldBe empty
  }

  it should "read the pace for a real paced host off the HostPolicies table" in {
    // The production lookup, not the fixture's stub — guards the wiring between
    // the policy row and the decorator.
    // 1400ms: 250ms and 500ms both throttled under German daytime load, and
    // 1000ms turned out to as well — a flat 60 req/min until 4 consecutive 429s
    // tripped the breaker into a ~5min DE-wide blackout, on a ~20min cycle.
    // ~43 req/min sits under the ~45 req/min Filmstarts actually let through.
    // See the policy's comment.
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(Paced) shouldBe Some(1400.millis)
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(Unpaced) shouldBe None
  }

  it should "pace Flicks (UK) so its 843-venue fan-out stops drawing 429s" in {
    // 200ms (~5 req/s) serialises the UK sweep so the concurrent bursts that trip
    // Flicks' limiter (Retry-After: 300-600s) never form. Coupled to the UK
    // cadence; see the policy comment and WorkerScrapeCadenceConfigSpec.
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)("https://www.flicks.co.uk/cinema/sessions/x/2026-07-31/") shouldBe Some(200.millis)
  }

  it should "let KINOWO_FLICKS_PACE_MS retune the Flicks pace without a restart" in {
    val flicks = "https://www.flicks.co.uk/cinema/sessions/x/2026-07-31/"
    val env = Env.of("KINOWO_FLICKS_PACE_MS" -> "350")
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(env).hostPace)(flicks) shouldBe Some(350.millis)
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(flicks) shouldBe Some(200.millis)
  }

  // Policy rows match by host SUFFIX, and `flicks.co.uk` does not match
  // `flicks.us` — so the US market is unpaced unless it carries its own row. An
  // unpaced Flicks host is the precise condition that produced the UK's 429 storm
  // (Retry-After 300-600s, whole venue-days lost), and the US corpus is ~6x the
  // UK's, so this is the one row the US sweep cannot ship without.
  it should "pace Flicks US on its own row rather than falling through unpaced" in {
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(FlicksUs) shouldBe Some(200.millis)
  }

  // The markets are INDEPENDENT, and this is what says so: retuning one leaves
  // the other untouched, because they are separate hosts on separate policy rows
  // with separate knobs. A US sweep can therefore be slowed (or sped up) without
  // touching the UK's tuned 200ms, and vice versa.
  it should "keep the US and UK Flicks paces independent of each other" in {
    val usRetuned = PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of("KINOWO_FLICKS_US_PACE_MS" -> "120")).hostPace)
    usRetuned(FlicksUs) shouldBe Some(120.millis)
    usRetuned(FlicksUk) shouldBe Some(200.millis)
    val ukRetuned = PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of("KINOWO_FLICKS_PACE_MS" -> "350")).hostPace)
    thePoint {
      ukRetuned(FlicksUk) shouldBe Some(350.millis)
      ukRetuned(FlicksUs) shouldBe Some(200.millis)
    }
  }

  // The pace gate buckets by full hostname, so the two markets never share a slot
  // queue: a call to one must not make a call to the other wait. Asserted on the
  // decorator itself rather than on the policy table, because THIS is the
  // property the sweep depends on — the table only decides the interval.
  it should "not make a US Flicks call wait behind a UK one" in {
    val (_, paced, slept, _) = flicksFixture()
    paced.get(FlicksUk)
    paced.get(FlicksUs)      // different host => its own queue => no wait
    slept shouldBe empty

    paced.get(FlicksUs)      // second call to the SAME host does wait
    thePoint {
      slept shouldBe List(200L)
    }
  }

  // ── US mid-tier chain origins ───────────────────────────────────────────
  // Same lesson as flicks.us above, three more times over: a host with no row of
  // its own is entirely UNPACED, and these are brand-new origins we started
  // fetching 79 venues from. Each row is asserted individually because a single
  // dropped row is invisible — the scrape just gets faster and the origin decides
  // what to do about it.

  it should "pace every US chain origin we scrape rather than letting one fall through unpaced" in {
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(
      "https://drafthouse.com/s/mother/v2/schedule/venue/lakeline") shouldBe Some(500.millis)
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(
      "https://www.showcasecinemas.com/page-data/sq/d/3836549025.json") shouldBe Some(500.millis)
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(
      "https://www.landmarktheatres.com/api/gatsby-source-boxofficeapi/schedule?theaters=x") shouldBe
      Some(500.millis)
  }

  // THE SUFFIX TRAP, in its sharpest form yet: National Amusements runs the
  // Showcase brand on BOTH `showcasecinemas.co.uk` and `showcasecinemas.com`.
  // Neither host is a dotted sub-domain of the other, so the US row must not be
  // read as covering the UK one (nor the reverse) — they are separate origins
  // with separate quotas, and conflating them would have one brand's sweep
  // spending the other's budget.
  it should "keep the US and UK Showcase brands on separate rows" in {
    val uk = "https://www.showcasecinemas.co.uk/page-data/sq/d/3836549025.json"
    val us = "https://www.showcasecinemas.com/page-data/sq/d/3836549025.json"
    // The UK brand has no row at all — it absorbs our natural concurrency, and
    // the US row must not silently start pacing it.
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(uk) shouldBe None
    PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(us) shouldBe Some(500.millis)
    withKnob("KINOWO_SHOWCASE_US_PACE_MS", "900") { env =>
      thePoint {
        PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(env).hostPace)(us) shouldBe Some(900.millis)
        PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(env).hostPace)(uk) shouldBe None
      }
    }
  }

  it should "let each US chain pace be retuned from /admin/config without a restart" in {
    val alamo    = "https://drafthouse.com/s/mother/v2/schedule/venue/lakeline"
    val landmark = "https://www.landmarktheatres.com/api/gatsby-source-boxofficeapi/schedule?theaters=x"
    withKnob("KINOWO_ALAMO_PACE_MS", "250") { env =>
      PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(env).hostPace)(alamo) shouldBe Some(250.millis)
      // …and only that one host: the knobs are per row, not global.
      PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(env).hostPace)(landmark) shouldBe Some(500.millis)
    }
    withKnob("KINOWO_LANDMARK_PACE_MS", "750") { env =>
      PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(env).hostPace)(landmark) shouldBe Some(750.millis)
      PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(env).hostPace)(alamo) shouldBe Some(500.millis)
    }
    thePoint {
      PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(alamo) shouldBe Some(500.millis)
    }
  }

  it should "let KINOWO_FILMSTARTS_PACE_MS retune the pace without a restart" in {
    // The point of the knob: Webedia publishes no rate limit, so the pace is
    // found empirically. Resolving per request means an /admin/config flip
    // applies to the very next request, with no worker restart or cold JVM.
    withKnob("KINOWO_FILMSTARTS_PACE_MS", "900") { env =>
      PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(env).hostPace)(Paced) shouldBe Some(900.millis)
    }
    thePoint {
      PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(Env.of()).hostPace)(Paced) shouldBe Some(1400.millis)
    }
  }

  it should "ignore a non-positive knob rather than unpacing the host" in {
    // 0 would read as "no gap at all" — the burst behaviour that drew the 429s
    // in the first place. Env.positiveLong drops it back to the compiled default.
    withKnob("KINOWO_FILMSTARTS_PACE_MS", "0") { env =>
      PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(env).hostPace)(Paced) shouldBe Some(1400.millis)
    }
    withKnob("KINOWO_FILMSTARTS_PACE_MS", "not-a-number") { env =>
      thePoint {
        PacedHttpFetch.configuredInterval(new _root_.settings.ProcessConfiguration(env).hostPace)(Paced) shouldBe Some(1400.millis)
      }
    }
  }

  /** An Env with one knob set — how a test drives a knob without touching the
   *  process environment. */
  private def withKnob[A](key: String, value: String)(body: Env => A): A = body(Env.of(key -> value))
}
