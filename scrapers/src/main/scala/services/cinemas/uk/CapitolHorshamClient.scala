package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Capitol, Horsham, read off its own site (`data/uk/roster.json` primary `capitolHorsham`, `https://www.thecapitolhorsham.com`):
 * the WordPress events API names every event with its kind, and the page of each screening event (a film, a Met Opera or NT
 * Live transmission: about 23 of the venue's 71) holds EVERY day and time on sale with its booking link and its details
 * ([[CapitolHorshamParser]]). A scrape is one request for the API and one for each screening, never one per day; the stage
 * shows are not read.
 *
 * flicks.co.uk, this venue's only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class CapitolHorshamClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    CapitolHorshamParser.screeningLinks(page(CapitolHorshamClient.Events)).flatMap(link => CapitolHorshamParser.film(page(link.stripPrefix(base)), link, cinema, today))
}

object CapitolHorshamClient {
  /** Every event with its page link and classes; 71 at once (`per_page=100`), so no paging. */
  val Events = "/wp-json/wp/v2/events?per_page=100&_fields=id,link,class_list"
}
