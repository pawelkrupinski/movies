package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * The Tivoli Theatre, Wimborne, read off its own site (`data/uk/roster.json` primary `tivoliWimborne`, `https://www.tivoliwimborne.co.uk`;
 * [[TivoliWimborneParser]]): the "Film & Satellite" category page lists every upcoming event of it (its pages 2, 3 ... repeat the same
 * list), and each event's page types its screenings, certificate, running time, cast and trailer. 1 + N requests (N the events), never
 * one for a day. The theatre's plays and concerts are other categories and never read.
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last listing.
 */
class TivoliWimborneClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    TivoliWimborneParser.events(page("/event-category/film-satellite/")).flatMap(event => TivoliWimborneParser.film(event, HttpRead.page(http, event.page), cinema, today))
}
