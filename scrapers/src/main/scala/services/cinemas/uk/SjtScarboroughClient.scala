package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Stephen Joseph Theatre, Scarborough, read off its own site for its FILMS only (`data/uk/roster.json` primary
 * `sjtScarborough`, `https://sjt.uk.com`): the events page names every event with its kind, and the page of each cinema
 * event (about 19 of the theatre's 66) holds EVERY showing with its booking link and the film's details
 * ([[SjtScarboroughParser]]). A scrape is one request for the programme and one for each cinema event, never one per day;
 * the stage shows are not read.
 *
 * flicks.co.uk, this venue's only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class SjtScarboroughClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    SjtScarboroughParser.cards(page("/events"), base).flatMap(card => SjtScarboroughParser.film(card, page(card.path), base + card.path, cinema, today))
}
