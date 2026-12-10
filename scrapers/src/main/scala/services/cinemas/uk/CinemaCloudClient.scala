package services.cinemas.uk

import java.time.{Instant, LocalDate}

import scala.concurrent.duration.*

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * One cinema of the CinemaCloud cinema-site template, read off its own site (`data/uk/roster.json` primary `cinemaCloud`, the
 * venue's origin): Olympic Studios Barnes (`olympiccinema.com`), The Cinema in the Power Station (`thecinemainthepowerstation.com`)
 * and The Cinema at Selfridges (`thecinemaatselfridges.com`). A venue's `/whats-on` page prints every day it sells, with every
 * time, so the days are ONE request, never one per day ([[CinemaCloudParser]]); each film's own page (`/film/<slug>`,
 * [[CinemaCloudFilmPage]]) is then read once per [[CinemaCloudClient.DetailTtl]] (through the chain's shared cache), for the facts, the people and the year (an upper bound) the listing lacks. The sites
 * do not print one page between them (a film a site does not show has a page without synopsis, and the Info notes and sound formats
 * are the venue's own), so each venue reads its own host.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). The sites answered a direct fetch
 * with the project's own User-Agent (2026-12-06); a failure throws, the scrape fails and the venue keeps its last listing.
 */
class CinemaCloudClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant,
  // The film pages' fetch: the catalogue's shared detail cache, so a film's page is fetched once per TTL, not on every scrape.
  filmPages: HttpFetch
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    CinemaCloudParser.films(page("/whats-on"), base, cinema, today).map(film => film.filmUrl.fold(film)(url => CinemaCloudFilmPage.enrich(film, HttpRead.page(filmPages, url))))
}

object CinemaCloudClient {
  /** How long the shared detail cache keeps a film page: inside the `DetailEnrich` refresh window (`CinemaScraperCatalogSpec`). */
  val DetailTtl: FiniteDuration = 2.hours
}
