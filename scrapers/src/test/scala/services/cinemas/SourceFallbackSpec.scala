package services.cinemas

import services.cinemas.FallbackHarness.{Service, boom, filmwebWith}
import services.cinemas.ScriptedCinemaScraper.{NoShowtimes, OneMovie}
import models.{CinemaMovie, Multikino, UkRoster}
import services.cinemas.UnreadLedger.unreadLedger
import services.fallback.{FallbackEvent, FallbackState}
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.common.{FallbackAfter, ListingReads, SourceFallbackScraper}

import java.time.Instant
import scala.concurrent.duration.*
import ratchets.testsupport.ThePoint.thePoint

class SourceFallbackSpec extends AnyFlatSpec with Matchers with org.scalatest.OptionValues {

  "SourceFallbackScraper" should "serve the primary and record a plain success when it's healthy" in {
    val h = new FallbackHarness(Seq(Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.scraper.fetch() shouldBe OneMovie
    h.bucket.successes shouldBe 1
    h.bucket.fallback  shouldBe false
    h.bucket.status    shouldBe "green"
    h.state shouldBe None                 // never failed → no state document
    h.primary.calls shouldBe 1            // filmweb never consulted
  }

  // Thin is judged on whatever was served: a healthy primary whose only screening
  // is past the next 72 hours (Harness clock is 2026-06-06 here, OneMovie screens
  // 06-10) stays green, marked thin.
  it should "mark a healthy primary's far-future-only listing thin, still green" in {
    val h = new FallbackHarness(Seq(Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.clock = Instant.parse("2026-06-06T08:00:00Z")
    h.scraper.fetch() shouldBe OneMovie
    h.bucket.status   shouldBe "green"
    h.bucket.thin     shouldBe true
    h.bucket.fallback shouldBe false
  }

  it should "not mark a healthy primary with a screening today thin" in {
    val h = new FallbackHarness(Seq(Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.scraper.fetch()
    h.bucket.thin shouldBe false
  }

  // Filmweb covering for a dead primary can itself carry only a stray far-off
  // slot — the Polonez shape behind a fallback. Each path that serves Filmweb
  // records its listing's thinness too. (Clock 2026-06-06; OneMovie screens 06-10.)
  it should "mark a Filmweb listing served on entering the fallback thin" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.clock = Instant.parse("2026-06-06T08:00:00Z")
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    h.scraper.fetch() shouldBe OneMovie
    h.bucket.fallback shouldBe true
    h.bucket.thin     shouldBe true
  }

  /** A venue whose primary lists nothing past its grace, four days before Filmweb's one screening: on the fallback, with what it served. */
  private def fallbackForAnEmptyPrimary(): (FallbackHarness, Seq[CinemaMovie]) = {
    val h = new FallbackHarness(Seq(Right(Seq.empty)), Some(filmwebWith(OneMovie)))
    h.clock = Instant.parse("2026-06-06T08:00:00Z")
    h.scraper.fetch()                       // grace starts: the primary's empty is served
    h.advance(6.hours + 1.minute)
    (h, h.scraper.fetch())                  // grace elapsed: enters the fallback
  }

  it should "mark a Filmweb listing served for an EMPTY primary thin" in {
    val (h, served) = fallbackForAnEmptyPrimary()
    served shouldBe OneMovie
    h.bucket.fallback shouldBe true
    h.bucket.thin     shouldBe true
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
  private def onFallbackAfterAThrow(): FallbackHarness = {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), base = 30.minutes)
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
    h.scraper.fetch() shouldBe OneMovie
    h.bucket.timestamp should not be entered  // this tick's own bucket
    h.primary.calls shouldBe primaryCalls   // the primary was left alone
    h.bucket.fallback shouldBe true
    h.bucket.thin     shouldBe true
  }

  it should "mark a Filmweb listing thin when a re-probed primary still throws" in {
    val h = onFallbackAfterAThrow()
    val primaryCalls = h.primary.calls
    val entered = h.bucket.timestamp
    h.clock = h.state.flatMap(_.nextPrimaryProbeAt).value.plusSeconds(60)
    h.scraper.fetch() shouldBe OneMovie
    h.bucket.timestamp should not be entered  // this tick's own bucket
    h.primary.calls shouldBe primaryCalls + 1   // re-probed, threw, Filmweb served
    h.bucket.fallback shouldBe true
    h.bucket.thin     shouldBe true
  }

  // ---- grace window: ride out short outages on last-good data, don't fall back yet ----

  it should "RE-RAISE (not fall back) on the first throw — inside the grace window Filmweb is never consulted" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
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

  it should "keep re-raising and NOT fall back while the outage is younger than the grace window" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // t0: grace starts
    h.advance(5.hours)             // still under 6h
    intercept[RuntimeException] { h.scraper.fetch() }  // still re-raises
    h.state.map(_.active) shouldBe Some(false)
    h.events shouldBe empty
    h.bucket.fallback shouldBe false
  }

  it should "fall back to Filmweb (ENTER) only once the primary has failed continuously for the grace window" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // t0: grace starts, re-raises
    h.advance(6.hours + 1.minute)  // past the grace window
    h.scraper.fetch() shouldBe OneMovie     // now served from Filmweb
    h.bucket.fallback shouldBe true         // the slot is marked "served via Filmweb"
    h.state.map(_.active) shouldBe Some(true)
    h.state.flatMap(_.fallbackRef) shouldBe Some("2180")
    h.state.map(_.consecutiveFailures) shouldBe Some(1)
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter)
  }

  it should "reset the grace clock when the primary recovers mid-window (a fresh outage starts over)" in {
    val h = new FallbackHarness(Seq(Left(boom), Right(OneMovie), Left(boom)), Some(filmwebWith(OneMovie)))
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
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    // Simulate a worker that recorded the first failure 7h ago and then restarted.
    h.store.put(FallbackState(
      cinema = Service, active = false, fallbackSource = "Filmweb", fallbackRef = Some("2180"),
      failingSince = Some(h.clock.minusMillis((7.hours).toMillis)), since = None, lastReason = Some("down"),
      consecutiveFailures = 0, lastPrimaryProbeAt = None, nextPrimaryProbeAt = None,
      updatedAt = h.clock.minusMillis((7.hours).toMillis), history = Nil
    ))
    h.scraper.fetch() shouldBe OneMovie     // one throw, clock already past 6h → ENTER
    h.state.map(_.active) shouldBe Some(true)
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter)
  }

  // A venue scraped every 10h would cross a 6h window on its SECOND failure; counting
  // runs instead waits for several separate failures however far apart they fall.
  private val ThreeRuns = Some(FallbackAfter.FailedRuns(3))

  it should "with a failed-runs trigger, fall back on the Nth separate failed run" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    h.tickSwallowing(); h.advance(1.hour)
    h.tickSwallowing(); h.advance(1.hour)
    h.events shouldBe empty                 // two failed runs: still riding it out
    h.scraper.fetch() shouldBe OneMovie     // the third: served from the fallback
    h.state.map(_.active) shouldBe Some(true)
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter)
  }

  // The reaper re-runs a failed venue on its next ticks, a minute apart: those
  // retries are the same run, or one bad minute would hand the venue over.
  it should "with a failed-runs trigger, count retries minutes apart as the same run" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    h.tickSwallowing(); h.advance(1.minute)
    h.tickSwallowing(); h.advance(1.minute)
    h.tickSwallowing()
    h.events shouldBe empty                 // one run and its two retries
    h.state.map(_.failedRuns) shouldBe Some(1)
  }

  it should "with a failed-runs trigger, not fall back on elapsed time alone" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    h.tickSwallowing(); h.advance(30.hours)
    h.tickSwallowing()
    h.events shouldBe empty
    h.state.map(_.active) shouldBe Some(false)
  }

  it should "with a failed-runs trigger, restart the count after a healthy run" in {
    val h = new FallbackHarness(Seq(Left(boom), Left(boom), Right(OneMovie), Left(boom), Left(boom)),
      Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    (1 to 5).foreach { _ => h.tickSwallowing(); h.advance(1.hour) }
    h.events shouldBe empty                 // 2 failures, a success, 2 failures: never 3 in a row
  }

  it should "with a failed-runs trigger, carry the count across a worker restart" in {
    val before = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    before.tickSwallowing(); before.advance(1.hour); before.tickSwallowing()
    val after = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns, store = before.store)
    after.clock = before.clock.plusMillis(1.hour.toMillis)
    after.scraper.fetch() shouldBe OneMovie
    after.events.map(_._2.event) shouldBe List(FallbackEvent.Enter)
  }

  // German venues carried Filmweb-wrapper state (a spell's clock, its UNCOVERED page)
  // before kinoprogramm.com became their fallback. That spell was another feed's: the
  // new one must count and page for itself, or a venue whose kinoprogramm page is
  // dead too is never paged.
  it should "start a fresh spell when the stored state was written by another fallback" in {
    val h = new FallbackHarness(Seq(Left(boom)), None, trigger = ThreeRuns, name = "Kinoprogramm")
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
    val h = new FallbackHarness(Seq(Right(OneMovie)), Some(filmwebWith(OneMovie)), name = "Kinoprogramm")
    val longAgo = h.clock.minusMillis(30.days.toMillis)
    h.store.put(FallbackState(
      cinema = Service, active = true, fallbackSource = "Filmweb", fallbackRef = None,
      failingSince = Some(longAgo), since = Some(longAgo), lastReason = Some("HTTP 503"),
      consecutiveFailures = 2, lastPrimaryProbeAt = Some(longAgo), nextPrimaryProbeAt = None,
      updatedAt = longAgo, history = List(FallbackEvent(longAgo, FallbackEvent.Enter, "HTTP 503"))
    ))
    h.scraper.fetch() shouldBe OneMovie
    h.state.map(_.active) shouldBe Some(false)
    h.state.map(_.fallbackSource) shouldBe Some("Kinoprogramm")
    h.state.map(_.history.last.event) shouldBe Some(FallbackEvent.Enter)   // the old spell's record is kept
  }

  // ---- empty-primary handling ----

  it should "treat an empty scrape with Filmweb data as a grace failure (keep the empty until the window elapses)" in {
    val h = new FallbackHarness(Seq(Right(NoShowtimes)), Some(filmwebWith(OneMovie)))
    h.scraper.fetch() shouldBe NoShowtimes  // empty returned as-is (no-op downstream keeps last-good)
    h.bucket.fallback shouldBe false
    h.bucket.status   shouldBe "zero"
    h.state.map(_.active) shouldBe Some(false)
    h.state.flatMap(_.failingSince) should not be empty
  }

  it should "fall back on a persistently-empty primary once the grace window elapses" in {
    val h = new FallbackHarness(Seq(Right(NoShowtimes)), Some(filmwebWith(OneMovie)))
    h.scraper.fetch()              // t0: empty, grace starts
    h.advance(6.hours + 1.minute)
    h.scraper.fetch() shouldBe OneMovie     // now served from Filmweb
    h.bucket.fallback shouldBe true
    h.state.map(_.active) shouldBe Some(true)
  }

  it should "NOT trip or start a grace clock when both the primary and Filmweb are empty (genuine empty, e.g. night)" in {
    val h = new FallbackHarness(Seq(Right(Seq.empty)), Some(filmwebWith(Seq.empty)))
    h.scraper.fetch() shouldBe empty
    h.bucket.zeroes   shouldBe 1
    h.bucket.fallback shouldBe false
    h.bucket.status   shouldBe "zero"
    h.state shouldBe None
    h.events shouldBe empty
  }

  it should "record the primary's failure (red) and RE-RAISE when it throws and Filmweb is unavailable, even past the window" in {
    val h = new FallbackHarness(Seq(Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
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
  }

  it should "fire UNCOVERED once per failing spell, not on every tick it stays down" in {
    val h = new FallbackHarness(Seq(Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    h.tickSwallowing()             // grace elapsed, nothing covers it → page
    h.advance(1.hour); h.tickSwallowing()
    h.advance(1.day);  h.tickSwallowing()
    h.state.map(_.history.size) shouldBe Some(1)
  }

  // A spell that began off its season pages UNCOVERED there, and the alert drops it: nothing serving a
  // rooftop in April is its winter. Taken as "already paged", that spell never paged when its season began.
  it should "fire UNCOVERED again once a spell that began off its season runs into the season" in {
    val h = new FallbackHarness(Seq(Left(boom)), filmweb = None, cinema = UkRoster("RooftopFilmClubStratfordRoofEast"))  // May..September
    h.clock = Instant.parse("2027-04-30T08:00:00Z")
    h.tickSwallowing()
    h.advance(6.hours + 1.minute); h.tickSwallowing()   // 04-30 14:01: uncovered, off season
    h.advance(1.hour);             h.tickSwallowing()
    h.advance(10.hours);           h.tickSwallowing()   // 05-01 01:01: the season has begun
    h.advance(1.hour);             h.tickSwallowing()
    h.advance(1.day);              h.tickSwallowing()
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Uncovered, FallbackEvent.Uncovered)
  }

  it should "re-arm the UNCOVERED event after the primary recovers and dies again" in {
    val h = new FallbackHarness(Seq(Left(boom), Left(boom), Right(OneMovie), Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    h.tickSwallowing()                    // spell 1 → page
    h.advance(1.minute)
    h.scraper.fetch() shouldBe OneMovie   // recovered: the grace clock is cleared
    h.advance(1.minute); h.tickSwallowing()   // spell 2 starts here, back inside the window
    h.advance(6.hours + 1.minute)
    h.tickSwallowing()                    // spell 2 elapses → fire again
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Uncovered, FallbackEvent.Uncovered)
  }

  // ---- once on fallback: existing backoff / recovery / paging semantics ----

  it should "skip the broken primary within the backoff window and serve Filmweb directly" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // t0: grace
    h.advance(6.hours + 1.minute)
    h.scraper.fetch()              // ENTER, nextProbe = now + 10min
    val callsAtEntry = h.primary.calls
    h.advance(1.minute)            // still within the 10-min window
    h.scraper.fetch() shouldBe OneMovie
    h.primary.calls shouldBe callsAtEntry   // primary NOT re-probed — served straight from Filmweb
    h.bucket.fallback shouldBe true
    h.state.map(_.active) shouldBe Some(true)
  }

  it should "fail the tick (red), not report it empty, when Filmweb throws within the backoff window" in {
    val filmweb = ScriptedCinemaScraper(List(Right(OneMovie), Left(new RuntimeException("filmweb down"))))
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmweb))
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
    val h = new FallbackHarness(Seq(Left(boom), Left(boom), Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // t0: grace
    h.advance(6.hours + 1.minute)
    h.scraper.fetch()              // ENTER
    h.advance(11.minutes)          // past nextProbe
    h.scraper.fetch() shouldBe OneMovie   // primary healthy again
    h.state.map(_.active) shouldBe Some(false)
    h.state.map(_.consecutiveFailures) shouldBe Some(0)
    h.state.flatMap(_.failingSince) shouldBe None
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter, FallbackEvent.Recovered)
  }

  it should "extend the backoff (PROBE_FAILED) when a re-probe finds the primary still down" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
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

  // A venue on its fallback is still served, so entering it is nothing to act on; PL and UK spells in
  // the week to 2026-10-19 paged ENTER, then RECOVERED four to seven hours later, with nobody doing
  // anything in between. A spell that has lasted a day is the one worth a person's look.
  it should "keep a day-long fallback spell to ENTER then one PROBE_FAILED per re-probe" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.onFallbackFor(hours = 23)
    h.events.map(_._2.event).head shouldBe FallbackEvent.Enter
    h.advance(1.hour)
    h.scraper.fetch()              // a day on fallback
    h.advance(1.hour)
    h.scraper.fetch()
    h.events.map(_._2.event) shouldBe FallbackEvent.Enter :: List.fill(25)(FallbackEvent.ProbeFailed)
  }

  it should "end a fallback spell that recovers within a day with RECOVERED" in {
    val h = new FallbackHarness(Seq.fill(5)(Left(boom)) :+ Right(OneMovie), Some(filmwebWith(OneMovie)))
    h.onFallbackFor(hours = 3)
    h.advance(1.hour)
    h.scraper.fetch() shouldBe OneMovie   // primary back → RECOVERED, unpaged like its ENTER
    h.events.map(_._2.event).last shouldBe FallbackEvent.Recovered
  }

  it should "fire no event when a cinema recovers while still in the grace window (never entered fallback)" in {
    val h = new FallbackHarness(Seq(Left(boom), Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // grace
    h.advance(11.minutes)          // well under the 6h window
    h.scraper.fetch() shouldBe OneMovie   // primary back → grace cleared, no event
    h.events shouldBe empty
  }

  it should "fire RECOVERED when the primary returns after a long spell" in {
    val h = new FallbackHarness(Seq.fill(27)(Left(boom)) :+ Right(OneMovie), Some(filmwebWith(OneMovie)))
    h.onFallbackFor(hours = 25)
    h.advance(1.hour)              // past the extended backoff
    h.scraper.fetch() shouldBe OneMovie   // primary back → RECOVERED
    h.state.map(_.active) shouldBe Some(false)
  }

  // ---- the fallback's own answer, as closure evidence ----
  // An uncovered venue whose fallback PAGE EXISTS but lists nothing is the shape a
  // closed cinema leaves; one whose fallback errors says nothing either way. The
  // state keeps the first apart from the second so a closure verdict can read it.

  it should "start an empty-fallback spell when an uncovered venue's fallback lists nothing, and extend it" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(NoShowtimes)))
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
    val h = new FallbackHarness(Seq(Left(boom)), Some(flaky))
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
    val h = new FallbackHarness(Seq(Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute); h.tickSwallowing()
    h.advance(1.day); h.tickSwallowing()
    h.state.value.emptyFallback shouldBe None
  }

  it should "end the empty-fallback spell when the primary recovers" in {
    val h = new FallbackHarness(Seq(Left(boom), Left(boom), Right(OneMovie)), Some(filmwebWith(NoShowtimes)))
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
    val h = new FallbackHarness(Seq(Left(boom)), Some(fallback))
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
    val h = new FallbackHarness(Seq(Left(boom)), Some(fallback))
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

  // ---- what a tick reports: completeness, and the source that served ----

  it should "report a tick served from an empty fallback as the primary's, complete, though the primary was skipped" in {
    val filmweb = ScriptedCinemaScraper(List(Right(OneMovie), Right(NoShowtimes)), repeatLast = true)
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmweb))
    h.onFallbackFor(hours = 0)
    h.advance(1.minute)                   // within the backoff: the primary is not read, Filmweb lists nothing
    val tick = h.scraper.fetchWithSource()
    tick.movies shouldBe empty
    tick.viaFallback shouldBe false
    tick.complete shouldBe true
  }

  it should "report a fallback tick complete only when the fallback's own pages all read" in {
    val partial = new StubCinemaScraper(Multikino, { ListingReads.pageFailed(new RuntimeException("day 2 down")); OneMovie })
    val h = new FallbackHarness(Seq(Left(boom)), Some(partial))
    h.tickSwallowing(); h.advance(6.hours + 1.minute)
    val tick = h.scraper.fetchWithSource()
    tick.viaFallback shouldBe true
    tick.complete shouldBe false
  }

  it should "report a primary tick incomplete when one of its pages failed, whatever the fallback read" in {
    val partial = new StubCinemaScraper(Multikino, { ListingReads.pageFailed(new RuntimeException("day 2 down")); OneMovie })
    val h = new FallbackHarness(Seq(Right(OneMovie)), Some(filmwebWith(OneMovie)))
    val scraper = new SourceFallbackScraper(partial, () => Some(filmwebWith(OneMovie)), "Filmweb", () => None, h.monitor, h.store, () => h.clock)
    val tick = scraper.fetchWithSource()
    tick.viaFallback shouldBe false
    tick.complete shouldBe false
  }

  // ---- a stored spell with no re-probe time is still on the fallback, and is re-probed ----

  it should "re-probe the primary of an active spell that has no next-probe time, and record its recovery in words" in {
    val h = new FallbackHarness(Seq(Right(OneMovie)), Some(filmwebWith(NoShowtimes)))
    val longAgo = h.clock.minusMillis(2.days.toMillis)
    h.store.put(FallbackState(
      cinema = Service, active = true, fallbackSource = "Filmweb", fallbackRef = None,
      failingSince = Some(longAgo), since = Some(longAgo), lastReason = Some("HTTP 503"),
      consecutiveFailures = 2, lastPrimaryProbeAt = Some(longAgo), nextPrimaryProbeAt = None,
      updatedAt = longAgo, history = Nil
    ))
    h.scraper.fetch() shouldBe OneMovie
    h.events.map(_._2.reason) shouldBe List("primary recovered")
    h.state.flatMap(_.lastReason) shouldBe Some("primary recovered")
  }

  it should "leave a clean stored state untouched by a healthy primary tick" in {
    val h = new FallbackHarness(Seq(Right(OneMovie)), Some(filmwebWith(OneMovie)))
    val longAgo = h.clock.minusMillis(2.days.toMillis)
    h.store.put(FallbackState(
      cinema = Service, active = false, fallbackSource = "Filmweb", fallbackRef = Some("2180"),
      failingSince = None, since = None, lastReason = Some("primary recovered"),
      consecutiveFailures = 0, lastPrimaryProbeAt = Some(longAgo), nextPrimaryProbeAt = None,
      updatedAt = longAgo, history = Nil
    ))
    val before = h.state
    h.scraper.fetch() shouldBe OneMovie
    h.state shouldBe before
  }

  // ---- the state's history: newest first, kept on every transition ----

  it should "record each transition at the head of the stored history" in {
    val h = new FallbackHarness(Seq(Left(boom), Left(boom), Left(boom), Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing(); h.advance(6.hours + 1.minute)
    h.scraper.fetch()                        // ENTER
    h.state.map(_.history.map(_.event)) shouldBe Some(List(FallbackEvent.Enter))
    h.advance(11.minutes)
    h.scraper.fetch()                        // PROBE_FAILED
    h.state.map(_.history.map(_.event)) shouldBe Some(List(FallbackEvent.ProbeFailed, FallbackEvent.Enter))
    h.advance(21.minutes)
    h.scraper.fetch() shouldBe OneMovie      // RECOVERED
    h.state.map(_.history.map(_.event)) shouldBe Some(List(FallbackEvent.Recovered, FallbackEvent.ProbeFailed, FallbackEvent.Enter))
  }

  // ---- an EMPTY primary while on the fallback ----

  it should "enter the fallback on an empty primary, then count an empty primary the fallback still covers as a failed re-probe" in {
    val h = new FallbackHarness(Seq(Left(boom), Right(NoShowtimes)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing(); h.advance(6.hours + 1.minute)
    h.scraper.fetch() shouldBe OneMovie       // the primary listed nothing, Filmweb did → ENTER
    h.advance(11.minutes)
    h.scraper.fetch() shouldBe OneMovie       // past the backoff: still empty → a failed re-probe, not a second ENTER
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter, FallbackEvent.ProbeFailed)
    h.state.map(_.consecutiveFailures) shouldBe Some(2)
  }

  it should "count an empty primary as a failed re-probe while on the fallback even when the fallback lists nothing now" in {
    val filmweb = ScriptedCinemaScraper(List(Right(OneMovie), Right(NoShowtimes)), repeatLast = true)
    val h = new FallbackHarness(Seq(Left(boom), Right(NoShowtimes)), Some(filmweb))
    h.tickSwallowing(); h.advance(6.hours + 1.minute)
    h.scraper.fetch() shouldBe OneMovie
    h.advance(11.minutes)
    h.scraper.fetch() shouldBe NoShowtimes
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter, FallbackEvent.ProbeFailed)
    h.state.map(_.active) shouldBe Some(true)
  }

  it should "re-raise the primary's throw on a re-probe while on the fallback when the fallback fails too" in {
    val filmweb = ScriptedCinemaScraper(List(Right(OneMovie), Left(new RuntimeException("filmweb down"))))
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmweb))
    h.tickSwallowing(); h.advance(6.hours + 1.minute)
    h.scraper.fetch() shouldBe OneMovie       // ENTER
    h.advance(11.minutes)
    intercept[RuntimeException] { h.scraper.fetch() }.getMessage shouldBe "primary down"
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter, FallbackEvent.ProbeFailed)
    h.bucket.failures should be >= 1
  }

  // ---- counting separate failed runs ----

  it should "with a failed-runs trigger, count a persisted spell's first failure after a restart as a further run" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = Some(FallbackAfter.FailedRuns(2)))
    h.store.put(FallbackState(
      cinema = Service, active = false, fallbackSource = "Filmweb", fallbackRef = Some("2180"),
      failingSince = Some(h.clock.minusMillis(1.hour.toMillis)), since = None, lastReason = Some("down"),
      consecutiveFailures = 0, lastPrimaryProbeAt = None, nextPrimaryProbeAt = None,
      updatedAt = h.clock.minusMillis(1.hour.toMillis), history = Nil, failedRuns = 1
    ))
    h.scraper.fetch() shouldBe OneMovie
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Enter)
  }

  it should "with a failed-runs trigger, keep the runs counted when a retry follows within the gap" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)), trigger = ThreeRuns)
    h.tickSwallowing(); h.advance(1.hour); h.tickSwallowing()
    h.advance(1.minute); h.tickSwallowing()   // a retry of the second run
    h.state.map(_.failedRuns) shouldBe Some(2)
  }

  it should "fire UNCOVERED for the spell after a recovery even when its first failure already reaches a one-run trigger" in {
    val h = new FallbackHarness(Seq(Left(boom), Left(boom), Right(OneMovie), Left(boom)), None, trigger = Some(FallbackAfter.FailedRuns(1)))
    h.tickSwallowing()                       // spell 1 → UNCOVERED
    h.advance(1.minute); h.tickSwallowing()  // a retry of the same run: already fired
    h.advance(1.minute); h.scraper.fetch() shouldBe OneMovie   // recovered: no spell
    h.advance(1.hour); h.tickSwallowing()    // spell 2's first failure
    h.events.map(_._2.event) shouldBe List(FallbackEvent.Uncovered, FallbackEvent.Uncovered)
  }
}
