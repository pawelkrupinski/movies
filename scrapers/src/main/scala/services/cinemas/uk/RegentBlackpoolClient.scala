package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Regent, Blackpool, read off its own site (`data/uk/roster.json` primary `regentBlackpool`, `https://theregentblackpool.co.uk`):
 * the cinema page is the whole film programme, a card for each screening with its day, time, synopsis and TicketSource booking link
 * ([[RegentBlackpoolParser]]). A scrape is that one request. The venue also runs antiques, auctions and hire from the same site; only
 * the cinema page is read.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class RegentBlackpoolClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = RegentBlackpoolParser.films(page("/cinema"), base, cinema, today)
}
