package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * A UK venue whose programme is a Squarespace EVENTS collection (`data/uk/roster.json` primary `squarespaceCinema`, the site's
 * origin and the collection's path: the Robert Burns Centre Film Theatre's `/all-listings`): the collection's
 * `?format=json` answer is EVERY upcoming event with its start, certificate, genre tags, synopsis, poster and booking link
 * ([[SquarespaceCinemaParser]]). A scrape is that one request, however many events. Booking links point at TicketSource,
 * which is kept and never fetched.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class SquarespaceCinemaClient(
  source: HttpFetch,
  origin: String,
  path:   String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = SquarespaceCinemaParser.films(page(path + SquarespaceCinemaClient.JsonFormat), base, cinema, today)
}

object SquarespaceCinemaClient {
  val JsonFormat = "?format=json"
}
