package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{DetailEnricher, DetailFetchOutcome, FilmDetail}
import tools.HttpFetch

/**
 * One cinema of Scott Cinemas, read off its own site (`data/uk/roster.json` primary `scottCinemas`, the venue's origin
 * `https://<town>.scottcinemas.co.uk`). The venue's `/nowshowing` page ends with an "All films / Advance booking" panel
 * that lists EVERY screening on sale, day by day, to the end of the booking window (three weeks for films, months for
 * event cinema: 2027-08-29 at Exmouth, 2026-12-12). So a venue is ONE request ([[ScottCinemasParser]]), never one per day;
 * its coming-soon page lists only films with nothing on sale yet ("tickets go on sale some weeks in advance").
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class ScottCinemasClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant,
  // The film pages' fetch: the catalogue's shared detail cache, so a film's page is fetched once per TTL for every Scott venue.
  detailHttp: HttpFetch
) extends OriginSiteClient(source, origin, venue, clock) with DetailEnricher {

  protected def films(today: LocalDate): Seq[CinemaMovie] = ScottCinemasParser.films(page("/nowshowing"), base, cinema, today)

  // ── deferred detail: the film page's trailer, which the listing lacks ──

  /** One group a venue: its listing links its own site's page, which every Scott site prints alike ([[DetailFetchOutcome.ownSitePage]]). */
  override val detailGroup: String = s"scott-cinemas|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`, the film page ([[ScottFilmPage]]). A ref off the venue's own site (the flicks.co.uk link a
   *  listing kept from the retired source) has no detail: an empty one, not a request that cannot say anything. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.ownSitePage(detailHttp, ref, scrapeHosts, Some(ScottCinemasClient.ReadingHost))(ScottFilmPage.parse)
}

object ScottCinemasClient {
  /** How long the shared detail cache keeps a film page: inside the `DetailEnrich` refresh window (`CinemaScraperCatalogSpec`). */
  val DetailTtl: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.DurationInt(2).hours

  /** The one host Scott's film pages are read at (every site answers any film's page). */
  val ReadingHost = "exmouth.scottcinemas.co.uk"
}
