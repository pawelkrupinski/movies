package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * The Empire Cinema Holyhead, read off its own site (`data/uk/roster.json` primary `holyheadCinema`, the site's origin;
 * [[HolyheadCinemaParser]]): its what's-on, coming-soon and events pages say which films it has, and each film's own page lists
 * every screening the film has and the facts the listings lack. 3 + N requests, never one for a day. A film whose page has no
 * screening on sale (coming soon) is no listing.
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last
 * listing.
 */
class HolyheadCinemaClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    Seq("/whats-on/", "/coming-soon/", "/events/").flatMap(path => HolyheadCinemaParser.filmUrls(page(path), base)).distinct
      .flatMap(url => HolyheadCinemaParser.film(HttpRead.page(http, url), url, cinema, today))
}
