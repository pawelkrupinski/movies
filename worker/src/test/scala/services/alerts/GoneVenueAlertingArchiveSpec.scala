package services.alerts

import models.{Cinema, KinoMuza, Multikino, ScrapeAttempt, UkRoster}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.scrapes.InMemoryScrapeArchiveRepository

import java.time.Instant
import scala.collection.mutable.ListBuffer
import tools.ThePoint.thePoint

/** A venue with no fallback that keeps answering "page gone" across separate scrape
 *  runs is the one outcome nothing else pages: Mephisto Augsburg sat 404ing for 69
 *  days before a Filmweb wrapper that could never serve it happened to say so. */
class GoneVenueAlertingArchiveSpec extends AnyFlatSpec with Matchers {

  private val Start = Instant.parse("2026-09-20T08:00:00Z")
  private val Gone  = "HttpStatusException: HTTP 404 for GET https://www.filmstarts.de/kinoprogramm/kino/A1560/"

  private class Harness(withFallback: Set[Cinema] = Set.empty, start: Instant = Start) {
    val pages   = ListBuffer.empty[String]
    val archive = new GoneVenueAlertingArchive(new InMemoryScrapeArchiveRepository,
      pagedElsewhere = withFallback.map(_.displayName), sendAlert = message => { pages += message; () })
    private var run = 0
    def failRun(cinema: Cinema = KinoMuza, error: String = Gone): Unit = {
      archive.record(ScrapeAttempt(cinema, Cinema.cityOf(cinema), start.plusSeconds(run * 36000L),
        listingComplete = true, films = Seq.empty, error = Some(error)))
      run += 1
    }
    /** A retry of the last run, a minute after it — the reaper's immediate retries. */
    def retry(cinema: Cinema = KinoMuza): Unit =
      archive.record(ScrapeAttempt(cinema, Cinema.cityOf(cinema), start.plusSeconds((run - 1) * 36000L + 60),
        listingComplete = true, films = Seq.empty, error = Some(Gone)))
    def emptyRun(cinema: Cinema = KinoMuza): Unit = {
      archive.record(ScrapeAttempt(cinema, Cinema.cityOf(cinema), start.plusSeconds(run * 36000L),
        listingComplete = true, films = Seq.empty))
      run += 1
    }
  }

  "GoneVenueAlertingArchive" should "page once the venue's page has been gone for three separate runs" in {
    val h = new Harness
    h.failRun(); h.failRun()
    h.pages shouldBe empty
    h.failRun()
    thePoint {
      h.pages should have size 1
      h.pages.head should (include (KinoMuza.displayName) and include ("3 scrape runs") and include (Gone))
    }
  }

  // A rooftop screen's page going away in winter is its season ending. In season it pages like any venue.
  it should "not page for a seasonal venue whose page goes away off its season" in {
    val rooftop = UkRoster("RooftopFilmClubStratfordRoofEast")   // UK window: May..September; Start is 2026-09-20
    val inSeason = new Harness
    (1 to 3).foreach(_ => inSeason.failRun(rooftop))
    inSeason.pages should have size 1

    val winter = new Harness(start = Instant.parse("2026-11-20T08:00:00Z"))
    (1 to 3).foreach(_ => winter.failRun(rooftop))
    thePoint {
      winter.pages shouldBe empty
    }
  }

  // Its winter runs still count, so by the season's first in-season run the count is far past three:
  // paging only on "exactly three" never paged at all for a rooftop that stayed gone into May.
  it should "page on the first in-season run of a spell that began off its season, and only once" in {
    val rooftop = UkRoster("RooftopFilmClubStratfordRoofEast")   // UK window: May..September
    val h = new Harness(start = Instant.parse("2027-04-29T08:00:00Z"))   // runs 10 h apart
    (1 to 4).foreach(_ => h.failRun(rooftop))        // 04-29 08:00 .. 04-30 14:00: off season
    h.pages shouldBe empty
    h.failRun(rooftop)                               // 05-01 00:00: the season's first run, its fifth
    h.retry(rooftop)
    h.failRun(rooftop)
    thePoint {
      h.pages should have size 1
      h.pages.head should (include (rooftop.displayName) and include ("5 scrape runs"))
    }
  }

  it should "page only once per failing spell" in {
    val h = new Harness
    (1 to 6).foreach(_ => h.failRun())
    thePoint {
      h.pages should have size 1
    }
  }

  // Retries of the third run keep the count AT three; paging on "is three" paged
  // once per retry — up to three times for one venue after a restart.
  it should "page once for the third run, not again for its retries" in {
    val h = new Harness
    (1 to 3).foreach(_ => h.failRun())
    h.retry(); h.retry()
    thePoint {
      h.pages should have size 1
    }
  }

  it should "page again for a new spell after the venue answered in between" in {
    val h = new Harness
    (1 to 3).foreach(_ => h.failRun())
    h.emptyRun()
    (1 to 3).foreach(_ => h.failRun())
    thePoint {
      h.pages should have size 2
    }
  }

  it should "stay quiet for a venue whose fallback already pages for it" in {
    val h = new Harness(withFallback = Set(KinoMuza))
    (1 to 3).foreach(_ => h.failRun())
    thePoint {
      h.pages shouldBe empty
    }
  }

  // An aggregator outage fails every venue it lists at once, and 1,515 German pages
  // would bury the one that means something. Only a page-gone answer says the venue
  // itself is the problem.
  it should "stay quiet for failures that do not say the page is gone" in {
    val h = new Harness
    (1 to 3).foreach(_ => h.failRun(error = "HttpStatusException: HTTP 503 for GET https://x/"))
    thePoint {
      h.pages shouldBe empty
    }
  }

  it should "count each venue's runs on their own" in {
    val h = new Harness
    h.failRun(KinoMuza); h.failRun(Multikino); h.failRun(KinoMuza); h.failRun(Multikino)
    h.pages shouldBe empty
    h.failRun(KinoMuza)
    thePoint {
      h.pages should have size 1
    }
  }

  // It sits outermost on every scrape the runner archives, so an attempt it files without the source's own word that
  // the venue lists no schedule leaves the archive unable to tell a closed venue from a broken parser — and the content
  // census counts every venue closed for the season as stale, the shape that held its alert firing for 44 hours
  // (17 US drive-ins, 2026-09-27..29).
  it should "file an empty scrape's own word that the venue lists no schedule" in {
    val underlying = new InMemoryScrapeArchiveRepository
    val archive    = new GoneVenueAlertingArchive(underlying, pagedElsewhere = Set.empty, sendAlert = _ => ())
    archive.record(ScrapeAttempt(KinoMuza, Cinema.cityOf(KinoMuza), Start, listingComplete = true, films = Seq.empty,
      emptyListing = models.EmptyListing.NoScheduleListed))
    thePoint {
      underlying.find(KinoMuza).flatMap(_.lastBarren).map(_.noScheduleListed) shouldBe Some(true)
      underlying.contentStamps().get(KinoMuza.displayName).map(_.noScheduleListed) shouldBe Some(true)
    }
  }

  "The page decision" should "watch only a failed attempt of a venue no other alert pages, and see a run already paged" in {
    val failed = models.BarrenAttempt(Start, models.ScrapeOutcome.Failed, Some(Gone), failedRuns = Some(3))
    thePoint {
      GoneVenueAlertingArchive.watched(KinoMuza, failed, pagedElsewhere = Set.empty) shouldBe true
      GoneVenueAlertingArchive.watched(KinoMuza, failed, pagedElsewhere = Set(KinoMuza.displayName)) shouldBe false
      GoneVenueAlertingArchive.watched(KinoMuza, failed.copy(outcome = models.ScrapeOutcome.Empty), Set.empty) shouldBe false
      GoneVenueAlertingArchive.alreadyPaged(KinoMuza, Some(failed)) shouldBe true
      GoneVenueAlertingArchive.alreadyPaged(KinoMuza, Some(failed.copy(failedRuns = Some(2)))) shouldBe false
      GoneVenueAlertingArchive.alreadyPaged(KinoMuza, None) shouldBe false
    }
  }

  it should "owe the page only to a watched attempt the one before did not page, reading `before` only when watched" in {
    val failed = models.BarrenAttempt(Start, models.ScrapeOutcome.Failed, Some(Gone), failedRuns = Some(3))
    thePoint {
      GoneVenueAlertingArchive.owesPage(KinoMuza, failed, Set.empty, Some(failed.copy(failedRuns = Some(2)))) shouldBe true
      GoneVenueAlertingArchive.owesPage(KinoMuza, failed, Set.empty, Some(failed)) shouldBe false
      GoneVenueAlertingArchive.owesPage(KinoMuza, failed, Set(KinoMuza.displayName), fail("read for an unwatched attempt")) shouldBe false
    }
  }
}
