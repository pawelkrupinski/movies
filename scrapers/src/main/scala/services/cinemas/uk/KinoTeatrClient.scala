package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * Kino-Teatr, St Leonards-on-Sea, read off its own Wix site (`data/uk/roster.json` primary `kinoTeatr`,
 * `https://www.kino-teatr.co.uk`): the day-to-day page is the whole programme, a card for each event with its facts line,
 * description and every day on sale ([[KinoTeatrParser]]). A scrape is that one request. TicketSource, where the cards sell, is kept
 * as the booking link and never fetched.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class KinoTeatrClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = KinoTeatrParser.films(page(""), base, cinema, today)
}
