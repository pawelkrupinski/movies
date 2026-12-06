package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * The Whitby Pavilion's cinema, read off its own site (`data/uk/roster.json` primary `whitbyPavilion`, `https://whitbypavilion.co.uk`;
 * [[WhitbyPavilionParser]]): the cinema archive lists every film with each screening and its Ticketmaster link, and each film's event
 * page adds its synopsis and poster. 1 + N requests (N the films), never one for a day.
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last listing.
 */
class WhitbyPavilionClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    WhitbyPavilionParser.listed(page("/event-type/cinema/"), today).map(listed => WhitbyPavilionParser.film(listed, HttpRead.page(http, listed.page), cinema))
}
