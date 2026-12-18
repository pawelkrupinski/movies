package services.identity

import java.time.{Clock, Instant, LocalDateTime, ZoneOffset}

import models.{Cinema, CinemaMovie, Movie, Showtime}
import services.movies.{ListingIntakeMetrics, SingleCountryNormalizer}
import services.scrapes.InMemoryScrapeGuardLedger
import services.scrapes.{InMemoryScrapeArchiveRepository, ScrapeArchiveReader, VersionedScrapeArchive}

/** What the intake specs share: a pinned clock, the evening every film screens from, and an intake over two archives. */
trait ListingIntakeFixture {
  protected val normalizer = SingleCountryNormalizer.titleNormalizer
  protected val clock      = Clock.fixed(Instant.parse("2026-09-26T10:00:00Z"), ZoneOffset.UTC)
  protected val start      = LocalDateTime.of(2026, 9, 27, 18, 0)

  /** `title` at `cinema`, screening `hours` after [[start]] each. */
  protected def film(cinema: Cinema, title: String, hours: Int*): CinemaMovie =
    CinemaMovie(Movie(title), cinema, None, None, None, Nil, Nil, hours.map(hour => Showtime(start.plusHours(hour.toLong), None)))

  /** The intake over `accepted` and `archive`, at most 3 rejections a venue, each listing it keeps handed to `published`. */
  protected def intakeOver(accepted: VersionedScrapeArchive, archive: ScrapeArchiveReader = new InMemoryScrapeArchiveRepository,
                           published: (Cinema, Seq[CinemaMovie]) => Unit = (_, _) => ()): IdentityListingIntake =
    new IdentityListingIntake(accepted, archive, new services.identity.ScrapeLanding(accepted, archive, new InMemoryScrapeGuardLedger, normalizer, 3, ListingIntakeMetrics.noop), normalizer, clock, published)
}
