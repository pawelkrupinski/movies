package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * Queen's Film Theatre, Belfast, read off its own site (`data/uk/roster.json` primary `qftBelfast`, `https://queensfilmtheatre.com`):
 * the all-films page lists every film with the days of its runs, and a film's own page every day and time it shows plus its
 * details ([[QftBelfastParser]]). The site's day pages and "at a glance" list stop two weeks out while 41 of 60 films run
 * further, so a scrape is one request for the programme and one for each film still to show (about 60), never one per day.
 *
 * flicks.co.uk, this venue's only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class QftBelfastClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    QftBelfastParser.cards(page("/whats-on/all-films"), base, today).flatMap(card => QftBelfastParser.film(card, page(card.path), base, cinema, today))
}
