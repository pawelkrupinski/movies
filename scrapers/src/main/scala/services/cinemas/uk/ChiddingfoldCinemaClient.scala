package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * Chiddingfold Village Hall Cinema, read off its own Wix site (`data/uk/roster.json` primary `chiddingfoldCinema`,
 * `https://www.chiddingfoldcinema.com`): the home page's "What's On" cards are the programme, and each film's Wix event page names
 * its start ([[ChiddingfoldCinemaParser]]). A scrape is the home page and one request for each film (a film a month, so two or three).
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class ChiddingfoldCinemaClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    ChiddingfoldCinemaParser.cards(page(""), base).flatMap(card => ChiddingfoldCinemaParser.film(card, page(card.eventUrl.stripPrefix(base)), cinema, today))
}
