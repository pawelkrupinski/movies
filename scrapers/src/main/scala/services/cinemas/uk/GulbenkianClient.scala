package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * The Gulbenkian, Canterbury, read off its own site (`data/uk/roster.json` primary `gulbenkian`, `https://thegulbenkian.co.uk`;
 * [[GulbenkianParser]]): the theme's what's-on fragment answers the WHOLE programme in one request, each event with its label (Film,
 * Live events, ...), certificate, running time and every screening with its ticket page; each film's own page then adds its whole
 * synopsis, director, trailer and poster. 1 + N requests (N the films), never one for a day.
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last listing.
 */
class GulbenkianClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    GulbenkianParser.listed(page(GulbenkianClient.ProgrammePath), today)
      .map(listed => GulbenkianParser.film(listed, HttpRead.page(http, listed.page), cinema))
}

object GulbenkianClient {
  /** The theme's what's-on loop: every event the venue has on sale, whatever the paging its own page asks for. */
  val ProgrammePath = "/wp-admin/admin-ajax.php?action=whatson_loop_handler"
}
