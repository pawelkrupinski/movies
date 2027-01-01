package services.cinemas

import services.alerts.FallbackAlert
import services.cinemas.FallbackHarness.{boom, filmwebWith}
import services.cinemas.ScriptedCinemaScraper.OneMovie
import services.cinemas.UnreadLedger.unreadLedger
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.fallback.FallbackEvent

import scala.concurrent.duration.*
import ratchets.testsupport.ThePoint.thePoint

/** The Telegram pages a fallback scraper's events resolve to (the state machine itself: the scrapers' SourceFallbackSpec). */
class SourceFallbackPagingSpec extends AnyFlatSpec with Matchers {

  /** The Telegram pages that would actually go out: what each onEvent resolves to via FallbackAlert, in fire order. */
  extension (h: FallbackHarness)
    private def alerts: Seq[String] = h.events.toList.flatMap { case (s, e) => FallbackAlert.messageFor(s, e, h.cinema.opening) }

  it should "record the primary's failure (red) and RE-RAISE when it throws and Filmweb is unavailable, even past the window" in {
    val h = FallbackHarness.uncoveredPastGrace()
    // It pages, because nothing else in the system will. It is not on fallback, so ENTER never fires; /uptime shows the
    // red row a ten-minute blip gets; and the country scrape-age alert goes quiet once ScrapeFreshnessPolicy parks the
    // venue. This page is the only thing that says "nobody is covering this cinema" (ODEON Basingstoke, a week).
    h.alerts should have size 1
    h.alerts.head should include ("nothing to serve either")
    h.alerts.head should include ("down 6h")
  }

  it should "page UNCOVERED once per failing spell, not on every tick it stays down" in {
    FallbackHarness.uncoveredForDays().alerts should have size 1
  }

  // A spell that began off its season pages UNCOVERED there, and the alert drops it: nothing serving a
  // rooftop in April is its winter. Taken as "already paged", that spell never paged when its season began.
  it should "page UNCOVERED again once a spell that began off its season runs into the season" in {
    thePoint {
      FallbackHarness.uncoveredIntoItsSeason().alerts should have size 1
    }
  }

  it should "re-arm the UNCOVERED page after the primary recovers and dies again" in {
    thePoint {
      FallbackHarness.uncoveredAgainAfterRecovery().alerts should have size 2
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
