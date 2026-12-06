package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * The Northampton Filmhouse, read off its own site (`data/uk/roster.json` primary `northamptonFilmhouse`,
 * `https://northamptonfilmhouse.com`; [[NorthamptonFilmhouseParser]]): the what's-on page links each film, and each film's page lists
 * every screening it has on sale with the facts the listing lacks. 1 + N requests (N the films), never one for a day.
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last listing.
 */
class NorthamptonFilmhouseClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    NorthamptonFilmhouseParser.filmUrls(page("/whats-on/"), base).flatMap(url => NorthamptonFilmhouseParser.film(HttpRead.page(http, url), url, cinema, today))
}
