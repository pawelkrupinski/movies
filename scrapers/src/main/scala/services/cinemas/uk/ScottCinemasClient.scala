package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{CinemaScraper, DetailEnricher, DetailFetchOutcome, FilmDetail}
import tools.HttpFetch

/**
 * One cinema of Scott Cinemas, read off its own site (`data/uk/roster.json` primary `scottCinemas`, the venue's origin
 * `https://<town>.scottcinemas.co.uk`). The venue's `/nowshowing` page ends with an "All Films / Advance Booking" panel
 * that lists EVERY screening on sale, day by day, to the end of the booking window (about three weeks: 2026-12-23 at
 * four venues, 12-24 at Sidmouth, 2026-12-03). So a venue is ONE request ([[ScottCinemasParser]]), never one per day;
 * its coming-soon page lists only films with nothing on sale yet ("tickets go on sale some weeks in advance").
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class ScottCinemasClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) with DetailEnricher {

  protected def films(today: LocalDate): Seq[CinemaMovie] = ScottCinemasParser.films(page("/nowshowing"), base, cinema, today)

  // ── deferred detail: the film page's trailer, which the listing lacks ──

  /** One group a venue: a film page is the venue's own link. */
  override val detailGroup: String = s"scott-cinemas|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`, the film page ([[ScottFilmPage]]). A ref off the venue's own site (the flicks.co.uk link a
   *  listing kept from the retired source) has no detail: an empty one, not a request that cannot say anything. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    if (CinemaScraper.hostsOf(ref) != scrapeHosts) Some(FilmDetail())
    else DetailFetchOutcome.page(http, ref).map(ScottFilmPage.parse)
}
