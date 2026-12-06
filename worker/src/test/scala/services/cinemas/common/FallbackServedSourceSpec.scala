package services.cinemas.common

import java.util.concurrent.atomic.AtomicReference
import models.{Cinema, CinemaMovie, Movie, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.UptimeMonitor
import services.fallback.InMemoryFallbackStore
import services.identity.IdentityListingIntake
import services.movies.{DepthGuardTime, InMemoryScrapeGuardLedger, ListingIntakeMetrics}
import services.movies.SingleCountryNormalizer.titleNormalizer
import services.scrapes.InMemoryScrapeArchiveRepository

import scala.concurrent.duration.Duration

/**
 * A tick the FALLBACK served (Filmweb, Flicks) is still the primary venue's, merely covered
 * while its own source is down. Measured against the primary's full board, a sparse
 * fallback listing was discarded by the depth guard — the very ticks the fallback exists
 * to serve; read as a rewire instead, it dropped every primary film it does not list on
 * each outage. The identity intake must take it additively: judged by neither guard,
 * withdrawing nothing, and leaving the primary as the venue's recorded source.
 */
class FallbackServedSourceSpec extends AnyFlatSpec with Matchers {

  private class Source(key: String, result: ListingLedger ?=> Seq[CinemaMovie]) extends CinemaScraper {
    val cinema: Cinema                     = Multikino
    def scrapeHosts: Set[String]           = Set.empty
    def fetch()(using ListingLedger): Seq[CinemaMovie]          = result
    override def sourceKey: Option[String] = Some(key)
  }

  private val Primary  = "multikino.pl/cinemas/0011"
  private val Fallback = "filmweb.pl/cinema/-2180"
  private val listing  = Seq(CinemaMovie(Movie("Dune"), Multikino, None, None, None, Nil, Nil,
    DepthGuardTime.showtimes(1)))

  private def intakeOver(ledger: InMemoryScrapeGuardLedger) =
    { val acc = new InMemoryScrapeArchiveRepository; val arch = new InMemoryScrapeArchiveRepository; new IdentityListingIntake(acc, arch, new services.identity.ScrapeLanding(acc, arch, ledger, titleNormalizer, 3, ListingIntakeMetrics.noop), titleNormalizer, DepthGuardTime.clock) }

  private def run(primary: CinemaScraper): Option[String] = {
    val ledger  = new InMemoryScrapeGuardLedger
    val intake  = intakeOver(ledger)
    val scraper = new SourceFallbackScraper(primary,
      fallback = () => Some(new Source(Fallback, listing)), fallbackName = "Filmweb", fallbackRef = () => Some("2180"),
      new UptimeMonitor(clock = DepthGuardTime.clock, sleep = _ => ()), new InMemoryFallbackStore, () => DepthGuardTime.clock.instant(), fallbackAfter = FallbackAfter.FailingFor(Duration.Zero))
    new CinemaScrapeRunner(intake, tools.SpecClock.Pinned).run(scraper)
    ledger.get(Multikino).flatMap(_.sourceKey)
  }

  "a scrape the fallback served" should "never record the fallback as the venue's source" in {
    run(new Source(Primary, throw new RuntimeException("primary down"))) shouldBe None
  }

  "a scrape the primary served" should "be recorded under the primary's source" in {
    run(new Source(Primary, listing)) shouldBe Some(Primary)
  }

  // A fallback serves BECAUSE the primary is broken, and it is usually the thinner of the two.
  // Read as a rewire, its first tick landed as the new baseline with both guards off, and the
  // replacement withdrew every primary film the fallback does not list — on every primary outage —
  // only for the primary's recovery to rewire them back. A fallback tick only ADDS.
  private def films(titles: String*)(showtimesEach: Int): Seq[CinemaMovie] = titles.map { t =>
    CinemaMovie(Movie(t, releaseYear = Some(2026)), Multikino, None, None, None, Nil, Nil,
      DepthGuardTime.showtimes(showtimesEach))
  }

  private final class Switchable(key: String) extends CinemaScraper {
    val listing = new AtomicReference[() => Seq[CinemaMovie]](() => Nil)
    val cinema: Cinema                     = Multikino
    def scrapeHosts: Set[String]           = Set.empty
    def fetch()(using ListingLedger): Seq[CinemaMovie]          = listing.get.apply()
    override def sourceKey: Option[String] = Some(key)
  }

  "a primary outage served from a thinner fallback" should "keep the primary's films, and recovery land normally" in {
    val ledger  = new InMemoryScrapeGuardLedger
    val intake  = intakeOver(ledger)
    val primary = new Switchable(Primary)
    val scraper = new SourceFallbackScraper(primary,
      fallback = () => Some(new Source(Fallback, films("Film 1", "Fallback Only")(2))), fallbackName = "Filmweb",
      fallbackRef = () => Some("2180"), new UptimeMonitor(clock = DepthGuardTime.clock, sleep = _ => ()), new InMemoryFallbackStore,
      () => DepthGuardTime.clock.instant(),
      baseBackoff = Duration.Zero, fallbackAfter = FallbackAfter.FailingFor(Duration.Zero)) // re-probe the primary on the very next tick
    val runner  = new CinemaScrapeRunner(intake, tools.SpecClock.Pinned)
    def stored(title: String): Int = intake.listingOf(Multikino).find(_.movie.title == title).map(_.showtimes.size).getOrElse(0)
    val board = (1 to 10).map(i => s"Film $i")

    primary.listing.set(() => films(board*)(8))
    runner.run(scraper)
    stored("Film 5") shouldBe 8

    primary.listing.set(() => throw new RuntimeException("primary down"))
    runner.run(scraper)
    stored("Fallback Only") shouldBe 2   // the fallback's listing lands…
    stored("Film 5") shouldBe 8          // …without pruning what only the primary lists
    ledger.get(Multikino).flatMap(_.sourceKey) shouldBe Some(Primary) // and is no new baseline

    primary.listing.set(() => films(board*)(8))
    runner.run(scraper)
    stored("Film 1") shouldBe 8
    stored("Film 5") shouldBe 8
    stored("Fallback Only") shouldBe 0   // the recovered primary's ordinary prune
  }

  // Completeness is the SERVING source's: the primary's half-read pages say nothing about the
  // fallback listing that replaced it, and the primary's own failed page makes its listing short.
  "a tick's completeness" should "be the serving source's reads, not the other source's" in {
    def scraper(primary: CinemaScraper) = new SourceFallbackScraper(primary,
      fallback = () => Some(new Source(Fallback, listing)), fallbackName = "Filmweb", fallbackRef = () => Some("2180"),
      new UptimeMonitor(clock = DepthGuardTime.clock, sleep = _ => ()), new InMemoryFallbackStore, () => DepthGuardTime.clock.instant(), fallbackAfter = FallbackAfter.FailingFor(Duration.Zero))
    val pageThenThrow = new Source(Primary, { ListingReads.pageFailed(new RuntimeException("day 2 down")); throw new RuntimeException("primary down") })
    scraper(pageThenThrow).fetchWithSource() should have (Symbol("viaFallback")(true), Symbol("complete")(true))
    val pageThenServe = new Source(Primary, { ListingReads.pageFailed(new RuntimeException("day 2 down")); listing })
    scraper(pageThenServe).fetchWithSource() should have (Symbol("viaFallback")(false), Symbol("complete")(false))
  }
}
