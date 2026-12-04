package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Fullarton, Castle Douglas, read off its own site (`data/uk/roster.json` primary `fullarton`, `https://thefullarton.co.uk`):
 * the home page is the whole programme, a card for each film or live broadcast with EVERY date on sale, its running time,
 * certificate, synopsis, trailer and TicketSource booking link ([[FullartonParser]]). A scrape is that one request, however
 * many films or days. The booking link is kept and TicketSource never fetched.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class FullartonClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = FullartonParser.films(page(""), base, cinema, today)
}
