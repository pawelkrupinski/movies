package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * An Lanntair, Stornoway (Isle of Lewis), read off its own site (`data/uk/roster.json` primary `anLanntairStornoway`,
 * `https://lanntair.com`): the On Screen category page links every film and film event, and each event's page is the film's
 * performances, certificate, running time, synopsis, director, poster and trailer ([[AnLanntairStornowayParser]]). A scrape is the category
 * page and one request for each event it links (an event page carries its own showings, so there is no cheaper read), never a request for a day.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class AnLanntairStornowayClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    AnLanntairStornowayParser.eventLinks(page("/events/category/onscreen/"), base).flatMap { link =>
      AnLanntairStornowayParser.film(page(link.stripPrefix(base)), link, cinema, today)
    }
}
