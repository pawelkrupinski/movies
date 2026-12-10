package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * The Depot, Lewes, read off its own site ([[LewesDepotParser]]): its home page, calendar, coming-up and event-cinema pages say
 * which films it has, and each film's own page lists every screening and the facts the listings lack. 4 + N requests (N is every
 * film and event the listings link, ~65 on 2026-12-05, of which the events are no film and give nothing); never one for a day.
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last
 * listing.
 */
// Kept duplication group (LewesDepotClient | TaposProgrammeClient): the clone is the 5-line constructor header (source, origin, venue,
// clock) that about 48 OriginSiteClient subclasses share; removing it is one data-driven client, a redesign of its own.
class LewesDepotClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    Seq("/", "/whats-on/calendar", "/whats-on/coming-up", "/whats-on/event-cinema").flatMap(path => LewesDepotParser.filmUrls(page(path), base)).distinct
      .flatMap(url => LewesDepotParser.film(HttpRead.page(http, url), url, cinema, today))
}
