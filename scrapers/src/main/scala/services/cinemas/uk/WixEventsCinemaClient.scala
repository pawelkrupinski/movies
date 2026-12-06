package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * A UK cinema on a Wix site whose programme is its Wix Events list (`data/uk/roster.json` primary `wixEventsCinema`: Empire
 * Cinema Sandwich; `wixMixedEventsCinema`: the New Vic, Tisbury, whose list holds music nights beside its films): Wix server-renders every event of the list into the home page's `wix-warmup-data`, one for each screening
 * with its start, title, synopsis, running time and poster, and the page's TicketSource links name each screening's booking page
 * by day and time ([[WixEventsCinemaParser]]); a venue with no seller of its own sells on the event's page. A scrape is that one request, however many events. TicketSource is never fetched.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class WixEventsCinemaClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant,
  programme: WixEventsCinemaParser.Programme = WixEventsCinemaParser.Programme.Films
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = WixEventsCinemaParser.films(page(programme.listPath), base, cinema, today, programme)
}
