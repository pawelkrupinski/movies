package services.cinemas

import services.cinemas.ScriptedCinemaScraper.{NoShowtimes, OneMovie}
import services.alerts.FallbackAlert
import models.{Cinema, CinemaMovie, Multikino, UkRoster}
import services.cinemas.UnreadLedger.unreadLedger
import services.fallback.{FallbackEvent, FallbackState, InMemoryFallbackStore}
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.UptimeMonitor
import services.cinemas.common.CinemaScraper
import services.cinemas.common.{FallbackAfter, SourceFallbackScraper}

import java.time.Instant
import scala.concurrent.duration._
import tools.ThePoint.thePoint

class SourceFallbackSpec extends AnyFlatSpec with Matchers with org.scalatest.OptionValues {

  private val Service = Multikino.displayName

  private def boom = new RuntimeException("primary down")

  private class Harness(
    primaryPlan: Seq[Either[Throwable, Seq[CinemaMovie]]],
    filmweb:     Option[CinemaScraper],
    base:        FiniteDuration = 10.minutes,
    grace:       FiniteDuration = 6.hours,
    trigger:     Option[FallbackAfter] = None,
    name:        String = "Filmweb",
    cinema:      Cinema = Multikino,
    // Shared across harnesses to model a worker restart: a fresh scraper, the same persisted state.
    val store:   InMemoryFallbackStore = new InMemoryFallbackStore
  ) {
    // Buckets follow the harness clock, so a tick moved into a later 15-minute
    // bucket is judged on its own; on the wall clock every tick shared one bucket.
    val monitor = new UptimeMonitor(clock = new java.time.Clock {
      def instant(): Instant                     = clock
      def getZone: java.time.ZoneId              = java.time.ZoneOffset.UTC
      override def withZone(zone: java.time.ZoneId): java.time.Clock = this
    }, sleep = _ => ())
    val primary = ScriptedCinemaScraper(primaryPlan, forCinema = cinema, repeatLast = true)
    var clock: Instant = Instant.parse("2026-06-10T08:00:00Z")
    /** The state of a fallback listing nothing since `first`, last seen so now. */
    def emptySpellSince(first: Instant): Option[FallbackState.EmptySpell] = Some(FallbackState.EmptySpell(since = first, lastSeen = clock))
    val events = collection.mutable.ListBuffer.empty[(FallbackState, FallbackEvent)]
    val scraper = new SourceFallbackScraper(
      primary,
      fallback = () => filmweb, fallbackName = name, fallbackRef = () => Some("2180"),
      monitor, store,
      now = () => clock, baseBackoff = base, maxBackoff = 60.minutes, fallbackAfter = trigger.getOrElse(FallbackAfter.FailingFor(grace)),
      onEvent = (s, e) => events += ((s, e))
    )
    def bucket = monitor.history(cinema.displayName).last   // newest: history is oldest-first
    def state  = store.get(cinema.displayName)
    def advance(d: FiniteDuration): Unit = clock = clock.plusMillis(d.toMillis)
    /** The Telegram pages that would actually go out — what each onEvent resolves
     *  to via FallbackAlert, in fire order. */
    def alerts: Seq[String] = events.toList.flatMap { case (s, e) => FallbackAlert.messageFor(s, e, cinema.opening) }
    /** Drive one failing tick, swallowing the re-raised throw a grace tick emits. */
    def tickSwallowing(): Unit = try { scraper.fetch(); () } catch { case _: RuntimeException => () }
  }

  private def filmwebWith(movies: Seq[CinemaMovie]) = ScriptedCinemaScraper(List.fill(99)(Right(movies)))

  "SourceFallbackScraper" should "serve the primary and record a plain success when it's healthy" in {
    val h = new Harness(Seq(Right(OneMovie)), Some(filmwebWith(OneMovie)))
    thePoint {
      h.scraper.fetch() shouldBe OneMovie
      h.bucket.successes shouldBe 1
      h.bucket.fallback  shouldBe false
      h.bucket.status    shouldBe "green"
      h.state shouldBe None                 // never failed → no state document
      h.primary.calls shouldBe 1            // filmweb never consulted
    }
  }

  // Thin is judged on whatever was served: a healthy primary whose only screening
  // is past the next 72 hours (Harness clock is 2026-06-06 here, OneMovie screens
  // 06-10) stays green, marked thin.
  it should "mark a healthy primary's far-future-only listing thin, still green" in {
    val h = new Harness(Seq(Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.clock = Instant.parse("2026-06-06T08:00:00Z")
    thePoint {
      h.scraper.fetch() shouldBe OneMovie
      h.bucket.status   shouldBe "green"
      h.bucket.thin     shouldBe true
      h.bucket.fallback shouldBe false
    }
  }

  it should "not mark a healthy primary with a screening today thin" in {
    val h = new Harness(Seq(Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.scraper.fetch()
    thePoint {
      h.bucket.thin shouldBe false
    }
  }

  // Filmweb covering for a dead primary can itself carry only a stray far-off
  // slot — the Polonez shape behind a fallback. Each path that serves Filmweb
  // records its listing's thinness too. (Clock 2026-06-06; OneMovie screens 06-10.)
  it should "mark a Filmweb listing served on entering the fallback thin" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.clock = Instant.parse("2026-06-06T08:00:00Z")
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    thePoint {
      h.scraper.fetch() shouldBe OneMovie
      h.bucket.fallback shouldBe true
      h.bucket.thin     shouldBe true
    }
  }

  /** A venue whose primary lists nothing past its grace, four days before Filmweb's one screening: on the fallback, with what it served. */
  private def fallbackForAnEmptyPrimary(): (Harness, Seq[CinemaMovie]) = {
    val h = new Harness(Seq(Right(Seq.empty)), Some(filmwebWith(OneMovie)))
    h.clock = Instant.parse("2026-06-06T08:00:00Z")
    h.scraper.fetch()                       // grace starts: the primary's empty is served
    h.advance(6.hours + 1.minute)
    (h, h.scraper.fetch())                  // grace elapsed: enters the fallback
  }

  it should "mark a Filmweb listing served for an EMPTY primary thin" in {
    val (h, served) = fallbackForAnEmptyPrimary()
    thePoint {
      served shouldBe OneMovie
      h.bucket.fallback shouldBe true
      h.bucket.thin     shouldBe true
    }
  }

  it should "keep marking a Filmweb listing thin while the venue stays on the fallback" in {
    val (h, _) = fallbackForAnEmptyPrimary()
    h.state.map(_.active) shouldBe Some(true)
    h.advance(20.minutes)                   // the 15-min bucket rolls over
    thePoint {
      h.scraper.fetch() shouldBe OneMovie     // served again from the fallback
      h.bucket.fallback shouldBe true
      h.bucket.thin     shouldBe true
    }
  }

  // The two remaining Filmweb-serving paths, each pinned by where the clock sits
  // relative to the stored next re-probe: before it, Filmweb is served without
  // touching the primary; after it, a primary that still throws falls back again.
  // A 30-minute backoff puts both ticks in a later bucket than the one entering
  // the fallback set, so each bucket's flags are that tick's own.
  private def onFallbackAfterAThrow(): Harness = {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), base = 30.minutes)
    h.clock = Instant.parse("2026-06-06T08:00:00Z")
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    h.scraper.fetch()                       // enters the fallback
    h.state.map(_.active) shouldBe Some(true)
    h
  }

  it should "mark a Filmweb listing thin when it's served before the primary is due a re-probe" in {
    val h = onFallbackAfterAThrow()
    val primaryCalls = h.primary.calls
    val entered = h.bucket.timestamp
    h.clock = h.state.flatMap(_.nextPrimaryProbeAt).value.minusSeconds(60)
    thePoint {
      h.scraper.fetch() shouldBe OneMovie
      h.bucket.timestamp should not be entered  // this tick's own bucket
      h.primary.calls shouldBe primaryCalls   // the primary was left alone
      h.bucket.fallback shouldBe true
      h.bucket.thin     shouldBe true
    }
  }

  it should "mark a Filmweb listing thin when a re-probed primary still throws" in {
    val h = onFallbackAfterAThrow()
    val primaryCalls = h.primary.calls
    val entered = h.bucket.timestamp
    h.clock = h.state.flatMap(_.nextPrimaryProbeAt).value.plusSeconds(60)
    thePoint {
      h.scraper.fetch() shouldBe OneMovie
      h.bucket.timestamp should not be entered  // this tick's own bucket
      h.primary.calls shouldBe primaryCalls + 1   // re-probed, threw, Filmweb served
      h.bucket.fallback shouldBe true
      h.bucket.thin     shouldBe true
    }
  }

  // ---- grace window: ride out short outages on last-good data, don't fall back yet ----

  it should "RE-RAISE (not fall back) on the first throw — inside the grace window Filmweb is never consulted" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    thePoint {
      intercept[RuntimeException] { h.scraper.fetch() }.getMessage shouldBe "primary down"
      h.bucket.failures shouldBe 1
      h.bucket.fallback shouldBe false               // NOT served via Filmweb
      h.bucket.status   shouldBe "red"
      h.state.map(_.active)               shouldBe Some(false)   // failing, but not on fallback
      h.state.flatMap(_.failingSince)     shouldBe Some(h.clock) // grace clock started
      h.state.map(_.consecutiveFailures)  shouldBe Some(0)
      h.state.map(_.history)              shouldBe Some(Nil)     // grace is not a fallback transition
      h.events shouldBe empty                                    // nothing to page
    }
  }

  it should "keep re-raising and NOT fall back while the outage is younger than the grace window" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // t0: grace starts
    h.advance(5.hours)             // still under 6h
    thePoint {
      intercept[RuntimeException] { h.scraper.fetch() }  // still re-raises
      h.state.map(_.active) shouldBe Some(false)
      h.events shouldBe empty
      h.bucket.fallback shouldBe false
    }
  }

  it should "fall back to Filmweb (ENTER) only once the primary has failed continuously for the grace window" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // t0: grace starts, re-raises
    h.advance(6.hours + 1.minute)  // past the grace window
    thePoint {
      h.scraper.fetch() shouldBe OneMovie     // now served from Filmweb
      h.bucket.fallback shouldBe true         // the slot is marked "served via Filmweb"
      h.state.map(_.active) shouldBe Some(true)
      h.state.flatMap(_.fallbackRef) shouldBe Some("2180")
      h.state.map(_.consecutiveFailures) shouldBe Some(1)
      h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter)
    }
  }

  it should "reset the grace clock when the primary recovers mid-window (a fresh outage starts over)" in {
    val h = new Harness(Seq(Left(boom), Right(OneMovie), Left(boom)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // t0: grace starts
    h.advance(5.hours)
    h.scraper.fetch() shouldBe OneMovie     // primary healthy again → clock cleared
    h.state.flatMap(_.failingSince) shouldBe None
    h.advance(2.hours)             // 7h since the FIRST failure, but the run was broken
    thePoint {
      intercept[RuntimeException] { h.scraper.fetch() }   // new outage: back in grace, re-raises
      h.state.map(_.active) shouldBe Some(false)
      h.events shouldBe empty        // did NOT enter fallback despite >6h since first-ever failure
    }
  }

  it should "enter immediately after a restart when the persisted grace clock is already older than the window" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    // Simulate a worker that recorded the first failure 7h ago and then restarted.
    h.store.put(FallbackState(
      cinema = Service, active = false, fallbackSource = "Filmweb", fallbackRef = Some("2180"),
      failingSince = Some(h.clock.minusMillis((7.hours).toMillis)), since = None, lastReason = Some("down"),
      consecutiveFailures = 0, lastPrimaryProbeAt = None, nextPrimaryProbeAt = None,
      updatedAt = h.clock.minusMillis((7.hours).toMillis), history = Nil
    ))
    thePoint {
      h.scraper.fetch() shouldBe OneMovie     // one throw, clock already past 6h → ENTER
      h.state.map(_.active) shouldBe Some(true)
      h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter)
    }
  }

  // A venue scraped every 10h would cross a 6h window on its SECOND failure; counting
  // runs instead waits for several separate failures however far apart they fall.
  private val ThreeRuns = Some(FallbackAfter.FailedRuns(3))

  it should "with a failed-runs trigger, fall back on the Nth separate failed run" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    h.tickSwallowing(); h.advance(1.hour)
    h.tickSwallowing(); h.advance(1.hour)
    thePoint {
      h.events shouldBe empty                 // two failed runs: still riding it out
      h.scraper.fetch() shouldBe OneMovie     // the third: served from the fallback
      h.state.map(_.active) shouldBe Some(true)
      h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter)
    }
  }

  // The reaper re-runs a failed venue on its next ticks, a minute apart: those
  // retries are the same run, or one bad minute would hand the venue over.
  it should "with a failed-runs trigger, count retries minutes apart as the same run" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    h.tickSwallowing(); h.advance(1.minute)
    h.tickSwallowing(); h.advance(1.minute)
    h.tickSwallowing()
    thePoint {
      h.events shouldBe empty                 // one run and its two retries
      h.state.map(_.failedRuns) shouldBe Some(1)
    }
  }

  it should "with a failed-runs trigger, not fall back on elapsed time alone" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    h.tickSwallowing(); h.advance(30.hours)
    h.tickSwallowing()
    thePoint {
      h.events shouldBe empty
      h.state.map(_.active) shouldBe Some(false)
    }
  }

  it should "with a failed-runs trigger, restart the count after a healthy run" in {
    val h = new Harness(Seq(Left(boom), Left(boom), Right(OneMovie), Left(boom), Left(boom)),
      Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    (1 to 5).foreach { _ => h.tickSwallowing(); h.advance(1.hour) }
    thePoint {
      h.events shouldBe empty                 // 2 failures, a success, 2 failures: never 3 in a row
    }
  }

  it should "with a failed-runs trigger, carry the count across a worker restart" in {
    val before = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    before.tickSwallowing(); before.advance(1.hour); before.tickSwallowing()
    val after = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns, store = before.store)
    after.clock = before.clock.plusMillis(1.hour.toMillis)
    thePoint {
      after.scraper.fetch() shouldBe OneMovie
      after.events.map(_._2.event) shouldBe List(FallbackEvent.Enter)
    }
  }

  // German venues carried Filmweb-wrapper state (a spell's clock, its UNCOVERED page)
  // before kinoprogramm.com became their fallback. That spell was another feed's: the
  // new one must count and page for itself, or a venue whose kinoprogramm page is
  // dead too is never paged.
  it should "start a fresh spell when the stored state was written by another fallback" in {
    val h = new Harness(Seq(Left(boom)), None, trigger = ThreeRuns, name = "Kinoprogramm")
    val longAgo = h.clock.minusMillis(30.days.toMillis)
    h.store.put(FallbackState(
      cinema = Service, active = false, fallbackSource = "Filmweb", fallbackRef = None,
      failingSince = Some(longAgo), since = None, lastReason = Some("HTTP 404"),
      consecutiveFailures = 0, lastPrimaryProbeAt = Some(longAgo), nextPrimaryProbeAt = None,
      updatedAt = longAgo, history = List(FallbackEvent(longAgo, FallbackEvent.Uncovered, "HTTP 404")),
      emptyFallback = Some(FallbackState.EmptySpell(longAgo, longAgo))
    ))
    h.tickSwallowing(); h.advance(1.hour)
    h.state.flatMap(_.failingSince) shouldBe Some(h.clock.minusMillis(1.hour.toMillis))   // its own clock
    h.state.flatMap(_.emptyFallback) shouldBe None      // Filmweb's silence is no evidence about kinoprogramm.com
    h.tickSwallowing(); h.advance(1.hour)
    h.tickSwallowing()
    thePoint {
      h.events.map(_._2.event) shouldBe List(FallbackEvent.Uncovered)
      h.state.map(_.history.last.event) shouldBe Some(FallbackEvent.Uncovered)   // the old spell's record is kept
    }
  }

  // A Filmweb spell still marked active when kinoprogramm.com took over must not outlive a
  // healthy primary: the fresh spell reads it as inactive, so the recovery path wrote nothing
  // and the row kept reading `active` to /metrics, /uptime and the boot's fallback tags.
  it should "clear another fallback's active state on the first healthy primary tick" in {
    val h = new Harness(Seq(Right(OneMovie)), Some(filmwebWith(OneMovie)), name = "Kinoprogramm")
    val longAgo = h.clock.minusMillis(30.days.toMillis)
    h.store.put(FallbackState(
      cinema = Service, active = true, fallbackSource = "Filmweb", fallbackRef = None,
      failingSince = Some(longAgo), since = Some(longAgo), lastReason = Some("HTTP 503"),
      consecutiveFailures = 2, lastPrimaryProbeAt = Some(longAgo), nextPrimaryProbeAt = None,
      updatedAt = longAgo, history = List(FallbackEvent(longAgo, FallbackEvent.Enter, "HTTP 503"))
    ))
    thePoint {
      h.scraper.fetch() shouldBe OneMovie
      h.state.map(_.active) shouldBe Some(false)
      h.state.map(_.fallbackSource) shouldBe Some("Kinoprogramm")
      h.state.map(_.history.last.event) shouldBe Some(FallbackEvent.Enter)   // the old spell's record is kept
    }
  }

  // ---- empty-primary handling ----

  it should "treat an empty scrape with Filmweb data as a grace failure (keep the empty until the window elapses)" in {
    val h = new Harness(Seq(Right(NoShowtimes)), Some(filmwebWith(OneMovie)))
    thePoint {
      h.scraper.fetch() shouldBe NoShowtimes  // empty returned as-is (no-op downstream keeps last-good)
      h.bucket.fallback shouldBe false
      h.bucket.status   shouldBe "zero"
      h.state.map(_.active) shouldBe Some(false)
      h.state.flatMap(_.failingSince) should not be empty
    }
  }

  it should "fall back on a persistently-empty primary once the grace window elapses" in {
    val h = new Harness(Seq(Right(NoShowtimes)), Some(filmwebWith(OneMovie)))
    h.scraper.fetch()              // t0: empty, grace starts
    h.advance(6.hours + 1.minute)
    thePoint {
      h.scraper.fetch() shouldBe OneMovie     // now served from Filmweb
      h.bucket.fallback shouldBe true
      h.state.map(_.active) shouldBe Some(true)
    }
  }

  it should "NOT trip or start a grace clock when both the primary and Filmweb are empty (genuine empty, e.g. night)" in {
    val h = new Harness(Seq(Right(Seq.empty)), Some(filmwebWith(Seq.empty)))
    thePoint {
      h.scraper.fetch() shouldBe empty
      h.bucket.zeroes   shouldBe 1
      h.bucket.fallback shouldBe false
      h.bucket.status   shouldBe "zero"
      h.state shouldBe None
      h.events shouldBe empty
    }
  }

  it should "record the primary's failure (red) and RE-RAISE when it throws and Filmweb is unavailable, even past the window" in {
    val h = new Harness(Seq(Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    thePoint {
      intercept[RuntimeException] { h.scraper.fetch() }.getMessage shouldBe "primary down"
      h.bucket.failures should be >= 1
      h.bucket.fallback shouldBe false
      h.bucket.status   shouldBe "red"
      h.state.map(_.active) shouldBe Some(false)  // can't fall back with no Filmweb → stays in grace
      // ...and it PAGES, because nothing else in the system will. It is not on
      // fallback, so ENTER never fires; /uptime shows the red row a ten-minute blip
      // gets; and the country scrape-age alert goes quiet once ScrapeFreshnessPolicy
      // parks the venue. This page is the only thing that says "nobody is covering
      // this cinema" — the state ODEON Basingstoke sat in for a week.
      h.events.map(_._2.event) shouldBe List(FallbackEvent.Uncovered)
      h.alerts should have size 1
      h.alerts.head should include ("nothing to serve either")
      h.alerts.head should include ("down 6h")
    }
  }

  it should "page UNCOVERED once per failing spell, not on every tick it stays down" in {
    val h = new Harness(Seq(Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    h.tickSwallowing()             // grace elapsed, nothing covers it → page
    h.advance(1.hour); h.tickSwallowing()
    h.advance(1.day);  h.tickSwallowing()
    thePoint {
      h.alerts should have size 1
      h.state.map(_.history.size) shouldBe Some(1)
    }
  }

  // A spell that began off its season pages UNCOVERED there, and the alert drops it: nothing serving a
  // rooftop in April is its winter. Taken as "already paged", that spell never paged when its season began.
  it should "page UNCOVERED again once a spell that began off its season runs into the season" in {
    val h = new Harness(Seq(Left(boom)), filmweb = None, cinema = UkRoster("RooftopFilmClubStratfordRoofEast"))  // May..September
    h.clock = Instant.parse("2027-04-30T08:00:00Z")
    h.tickSwallowing()
    h.advance(6.hours + 1.minute); h.tickSwallowing()   // 04-30 14:01: uncovered, off season
    h.advance(1.hour);             h.tickSwallowing()
    h.alerts shouldBe empty
    h.advance(10.hours);           h.tickSwallowing()   // 05-01 01:01: the season has begun
    h.advance(1.hour);             h.tickSwallowing()
    h.advance(1.day);              h.tickSwallowing()
    thePoint {
      h.alerts should have size 1
      h.events.map(_._2.event) shouldBe List(FallbackEvent.Uncovered, FallbackEvent.Uncovered)
    }
  }

  it should "re-arm the UNCOVERED page after the primary recovers and dies again" in {
    val h = new Harness(Seq(Left(boom), Left(boom), Right(OneMovie), Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    h.tickSwallowing()                    // spell 1 → page
    h.advance(1.minute)
    h.scraper.fetch() shouldBe OneMovie   // recovered: the grace clock is cleared
    h.advance(1.minute); h.tickSwallowing()   // spell 2 starts here, back inside the window
    h.alerts should have size 1               // ...so no page yet
    h.advance(6.hours + 1.minute)
    h.tickSwallowing()                    // spell 2 elapses → page again
    thePoint {
      h.alerts should have size 2
    }
  }

  // ---- once on fallback: existing backoff / recovery / paging semantics ----

  it should "skip the broken primary within the backoff window and serve Filmweb directly" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // t0: grace
    h.advance(6.hours + 1.minute)
    h.scraper.fetch()              // ENTER, nextProbe = now + 10min
    val callsAtEntry = h.primary.calls
    h.advance(1.minute)            // still within the 10-min window
    thePoint {
      h.scraper.fetch() shouldBe OneMovie
      h.primary.calls shouldBe callsAtEntry   // primary NOT re-probed — served straight from Filmweb
      h.bucket.fallback shouldBe true
      h.state.map(_.active) shouldBe Some(true)
    }
  }

  it should "fail the tick (red), not report it empty, when Filmweb throws within the backoff window" in {
    val filmweb = ScriptedCinemaScraper(List(Right(OneMovie), Left(new RuntimeException("filmweb down"))))
    val h = new Harness(Seq(Left(boom)), Some(filmweb))
    h.tickSwallowing()             // t0: grace
    h.advance(6.hours + 1.minute)
    h.scraper.fetch() shouldBe OneMovie   // ENTER, served from Filmweb
    h.advance(1.minute)            // within the backoff: Filmweb is the only source this tick…
    // …and it is down, so the tick failed. It used to come back as an empty success.
    thePoint {
      the[RuntimeException] thrownBy h.scraper.fetch() should have message "filmweb down"
      h.bucket.failures should be > 0
    }
  }

  it should "re-probe after the backoff window and RECOVER when the primary returns" in {
    val h = new Harness(Seq(Left(boom), Left(boom), Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // t0: grace
    h.advance(6.hours + 1.minute)
    h.scraper.fetch()              // ENTER
    h.advance(11.minutes)          // past nextProbe
    thePoint {
      h.scraper.fetch() shouldBe OneMovie   // primary healthy again
      h.state.map(_.active) shouldBe Some(false)
      h.state.map(_.consecutiveFailures) shouldBe Some(0)
      h.state.flatMap(_.failingSince) shouldBe None
      h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter, FallbackEvent.Recovered)
    }
  }

  it should "extend the backoff (PROBE_FAILED) when a re-probe finds the primary still down" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // t0: grace
    h.advance(6.hours + 1.minute)
    h.scraper.fetch()                          // ENTER, consecutive=1, nextProbe=+10min
    val firstNext = h.state.flatMap(_.nextPrimaryProbeAt).get
    h.advance(11.minutes)
    h.scraper.fetch()                          // re-probe: still down → PROBE_FAILED, consecutive=2
    h.state.map(_.consecutiveFailures) shouldBe Some(2)
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter, FallbackEvent.ProbeFailed)
    // consecutive=2 → backoff doubles to 20min, so the new probe time is further out.
    val secondNext = h.state.flatMap(_.nextPrimaryProbeAt).get
    thePoint {
      java.time.Duration.between(h.clock, secondNext).toMinutes shouldBe 20L
      secondNext.isAfter(firstNext) shouldBe true
    }
  }

  /** Fail through the grace window into fallback, then re-probe (still down) once an hour for `hours`. */
  private def onFallbackFor(h: Harness, hours: Int): Unit = {
    h.tickSwallowing()             // grace
    h.advance(6.hours + 1.minute)
    h.scraper.fetch()              // ENTER
    (1 to hours).foreach { _ => h.advance(1.hour); h.scraper.fetch() }   // past each backoff → PROBE_FAILED
  }

  // A venue on its fallback is still served, so entering it is nothing to act on; PL and UK spells in
  // the week to 2026-10-19 paged ENTER, then RECOVERED four to seven hours later, with nobody doing
  // anything in between. A spell that has lasted a day is the one worth a person's look.
  it should "page a fallback spell once it has lasted a day, not on entering it, and only once" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    onFallbackFor(h, hours = 23)
    h.events.map(_._2.event).head shouldBe FallbackEvent.Enter
    h.alerts shouldBe empty
    h.advance(1.hour)
    h.scraper.fetch()              // a day on fallback → page
    h.alerts should have size 1
    h.alerts.head should include ("serving via Filmweb fallback for 24h")
    h.advance(1.hour)
    h.scraper.fetch()
    thePoint {
      h.alerts should have size 1    // later re-probes do not re-page
    }
  }

  it should "page nothing for a fallback spell that recovers within a day" in {
    val h = new Harness(Seq.fill(5)(Left(boom)) :+ Right(OneMovie), Some(filmwebWith(OneMovie)))
    onFallbackFor(h, hours = 3)
    h.advance(1.hour)
    thePoint {
      h.scraper.fetch() shouldBe OneMovie   // primary back → RECOVERED, unpaged like its ENTER
      h.events.map(_._2.event).last shouldBe FallbackEvent.Recovered
      h.alerts shouldBe empty
    }
  }

  it should "NOT page when a cinema recovers while still in the grace window (never entered fallback)" in {
    val h = new Harness(Seq(Left(boom), Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // grace
    h.advance(11.minutes)          // well under the 6h window
    thePoint {
      h.scraper.fetch() shouldBe OneMovie   // primary back → grace cleared, no event
      h.events shouldBe empty
      h.alerts shouldBe empty
    }
  }

  it should "page RECOVERED when the primary returns after a spell that paged" in {
    val h = new Harness(Seq.fill(27)(Left(boom)) :+ Right(OneMovie), Some(filmwebWith(OneMovie)))
    onFallbackFor(h, hours = 25)
    h.advance(1.hour)              // past the extended backoff
    thePoint {
      h.scraper.fetch() shouldBe OneMovie   // primary back → RECOVERED
      h.state.map(_.active) shouldBe Some(false)
      h.alerts should have size 2
      h.alerts.head  should include ("serving via Filmweb fallback")
      h.alerts.last  should include ("recovered")
    }
  }

  // ---- the fallback's own answer, as closure evidence ----
  // An uncovered venue whose fallback PAGE EXISTS but lists nothing is the shape a
  // closed cinema leaves; one whose fallback errors says nothing either way. The
  // state keeps the first apart from the second so a closure verdict can read it.

  it should "start an empty-fallback spell when an uncovered venue's fallback lists nothing, and extend it" in {
    val h = new Harness(Seq(Left(boom)), Some(filmwebWith(NoShowtimes)))
    h.tickSwallowing()
    h.state.value.emptyFallback shouldBe None           // grace ticks never consult the fallback
    h.advance(6.hours + 1.minute)
    val first = h.clock
    h.tickSwallowing()
    h.state.value.emptyFallback shouldBe h.emptySpellSince(first)
    h.advance(1.day); h.tickSwallowing()
    thePoint {
      h.state.value.emptyFallback shouldBe h.emptySpellSince(first)
    }
  }

  it should "leave the empty-fallback spell alone when the fallback errors" in {
    val flaky = ScriptedCinemaScraper(List(Right(NoShowtimes), Left(new RuntimeException("fallback down")), Right(NoShowtimes)))
    val h = new Harness(Seq(Left(boom)), Some(flaky))
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    val first = h.clock
    h.tickSwallowing()                                  // listed empty
    h.advance(1.day); h.tickSwallowing()                // errored: neither proves nor disproves
    h.state.value.emptyFallback shouldBe Some(FallbackState.EmptySpell(since = first, lastSeen = first))
    h.advance(1.day); h.tickSwallowing()                // listed empty again
    thePoint {
      h.state.value.emptyFallback shouldBe h.emptySpellSince(first)
    }
  }

  it should "record no empty-fallback spell for a venue with no fallback at all" in {
    val h = new Harness(Seq(Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute); h.tickSwallowing()
    h.advance(1.day); h.tickSwallowing()
    thePoint {
      h.state.value.emptyFallback shouldBe None
    }
  }

  it should "end the empty-fallback spell when the primary recovers" in {
    val h = new Harness(Seq(Left(boom), Left(boom), Right(OneMovie)), Some(filmwebWith(NoShowtimes)))
    h.tickSwallowing()
    h.advance(6.hours + 1.minute); h.tickSwallowing()
    h.state.value.emptyFallback shouldBe defined
    h.advance(1.day)
    thePoint {
      h.scraper.fetch() shouldBe OneMovie
      h.state.value.emptyFallback shouldBe None
    }
  }

  it should "start an empty-fallback spell when a venue already on fallback sees the fallback go empty" in {
    // Closed while on fallback: the primary keeps failing its re-probes and the
    // fallback, which had been serving, now lists nothing.
    val fallback = ScriptedCinemaScraper(List(Right(OneMovie)) ++ List.fill(20)(Right(NoShowtimes)))
    val h = new Harness(Seq(Left(boom)), Some(fallback))
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    h.scraper.fetch() shouldBe OneMovie                 // ENTER: the fallback served
    h.state.value.emptyFallback shouldBe None
    h.advance(1.day)
    val emptied = h.clock
    h.tickSwallowing()                                  // re-probe fails, fallback lists nothing
    h.advance(1.day); h.tickSwallowing()
    thePoint {
      h.state.value.emptyFallback shouldBe Some(FallbackState.EmptySpell(since = emptied, lastSeen = h.clock))
    }
  }

  // A second listing that answers 404/410 for the venue has DROPPED it, which an empty listing
  // has not: its spell is kept apart, with the answer itself, so a closure verdict can quote it.
  it should "start a dropped-fallback spell when the fallback's page answers 404, and keep it apart from an empty one" in {
    val dropped = new tools.HttpStatusException(404, "GET", "https://www.kinoprogramm.com/kino/x/", None)
    val fallback = ScriptedCinemaScraper(List(Left(dropped), Left(dropped), Left(new RuntimeException("fallback down")), Right(NoShowtimes)))
    val h = new Harness(Seq(Left(boom)), Some(fallback))
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    val first = h.clock
    h.tickSwallowing()
    h.state.value.droppedFallback shouldBe Some(FallbackState.DroppedSpell(first, first,
      "HttpStatusException: HTTP 404 for GET https://www.kinoprogramm.com/kino/x/"))
    h.state.value.emptyFallback shouldBe None
    h.advance(1.day); h.tickSwallowing()
    h.state.value.droppedFallback.map(_.lastSeen) shouldBe Some(h.clock)
    h.advance(1.day); h.tickSwallowing()                // a non-durable error proves nothing either way
    h.state.value.droppedFallback.map(_.since) shouldBe Some(first)
    h.advance(1.day); h.tickSwallowing()                // the page exists again: it lists nothing, it has not dropped the venue
    thePoint {
      h.state.value.droppedFallback shouldBe None
      h.state.value.emptyFallback.map(_.since) shouldBe Some(h.clock)
    }
  }
}
