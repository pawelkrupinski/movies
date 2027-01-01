package services.cinemas

import services.alerts.FallbackAlert
import services.cinemas.FallbackHarness.{boom, filmwebWith}
import services.cinemas.ScriptedCinemaScraper.OneMovie
import services.cinemas.UnreadLedger.unreadLedger
import models.UkRoster
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.fallback.FallbackEvent

import java.time.Instant
import scala.concurrent.duration.*
import ratchets.testsupport.ThePoint.thePoint

/** The Telegram pages a fallback scraper's events resolve to (the state machine itself: the scrapers' SourceFallbackSpec). */
class SourceFallbackPagingSpec extends AnyFlatSpec with Matchers {

  /** The Telegram pages that would actually go out: what each onEvent resolves to via FallbackAlert, in fire order. */
  extension (h: FallbackHarness)
    private def alerts: Seq[String] = h.events.toList.flatMap { case (s, e) => FallbackAlert.messageFor(s, e, h.cinema.opening) }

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
    h.alerts should have size 1
    h.alerts.head should include ("nothing to serve either")
    h.alerts.head should include ("down 6h")
  }

  it should "page UNCOVERED once per failing spell, not on every tick it stays down" in {
    val h = new FallbackHarness(Seq(Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    h.tickSwallowing()             // grace elapsed, nothing covers it → page
    h.advance(1.hour); h.tickSwallowing()
    h.advance(1.day);  h.tickSwallowing()
    h.alerts should have size 1
    h.state.map(_.history.size) shouldBe Some(1)
  }

  // A spell that began off its season pages UNCOVERED there, and the alert drops it: nothing serving a
  // rooftop in April is its winter. Taken as "already paged", that spell never paged when its season began.
  it should "page UNCOVERED again once a spell that began off its season runs into the season" in {
    val h = new FallbackHarness(Seq(Left(boom)), filmweb = None, cinema = UkRoster("RooftopFilmClubStratfordRoofEast"))  // May..September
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
    val h = new FallbackHarness(Seq(Left(boom), Left(boom), Right(OneMovie), Left(boom)), filmweb = None)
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

  // A venue on its fallback is still served, so entering it is nothing to act on; PL and UK spells in
  // the week to 2026-10-19 paged ENTER, then RECOVERED four to seven hours later, with nobody doing
  // anything in between. A spell that has lasted a day is the one worth a person's look.
  it should "page a fallback spell once it has lasted a day, not on entering it, and only once" in {
    val h = new FallbackHarness(Seq(Left(boom)), Some(filmwebWith(OneMovie)))
    h.onFallbackFor(hours = 23)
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
    val h = new FallbackHarness(Seq.fill(5)(Left(boom)) :+ Right(OneMovie), Some(filmwebWith(OneMovie)))
    h.onFallbackFor(hours = 3)
    h.advance(1.hour)
    h.scraper.fetch() shouldBe OneMovie   // primary back → RECOVERED, unpaged like its ENTER
    h.events.map(_._2.event).last shouldBe FallbackEvent.Recovered
    h.alerts shouldBe empty
  }

  it should "NOT page when a cinema recovers while still in the grace window (never entered fallback)" in {
    val h = new FallbackHarness(Seq(Left(boom), Right(OneMovie)), Some(filmwebWith(OneMovie)))
    h.tickSwallowing()             // grace
    h.advance(11.minutes)          // well under the 6h window
    h.scraper.fetch() shouldBe OneMovie   // primary back → grace cleared, no event
    h.events shouldBe empty
    h.alerts shouldBe empty
  }

  it should "page RECOVERED when the primary returns after a spell that paged" in {
    val h = new FallbackHarness(Seq.fill(27)(Left(boom)) :+ Right(OneMovie), Some(filmwebWith(OneMovie)))
    h.onFallbackFor(hours = 25)
    h.advance(1.hour)              // past the extended backoff
    h.scraper.fetch() shouldBe OneMovie   // primary back → RECOVERED
    h.state.map(_.active) shouldBe Some(false)
    h.alerts should have size 2
    h.alerts.head  should include ("serving via Filmweb fallback")
    h.alerts.last  should include ("recovered")
  }
}
