package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Fraser Centre, Tranent, read off its own site (`data/uk/roster.json` primary `fraserCentre`, `https://www.thefrasercentre.com`):
 * the "Films & Live Events" page is the whole programme, every film with every day it shows, its running time, certificate, synopsis,
 * poster and trailer ([[FraserCentreParser]]). A scrape is that one request. The booking link is TicketSource's, kept and never fetched.
 * Only rows with a running time are films; the centre's live events are left out.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class FraserCentreClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = FraserCentreParser.films(page("/films-live-events/"), base, cinema, today)
}
