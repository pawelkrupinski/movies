package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Sherborne Cinema, Gloucester, read off its own site (`data/uk/roster.json` primary `sherborneCinema`,
 * `https://www.sherbornecinema.co.uk`): the programme page prints EVERY day it has a programme for with each film's
 * certificate, running time, times and booking links, and the film-info page holds one block for each film with its
 * synopsis, credits and trailer ([[SherborneCinemaParser]]). A scrape is those two requests, however many days or films.
 * Booking links point at TicketSource, which is kept as the booking URL and never fetched.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class SherborneCinemaClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    SherborneCinemaParser.films(page(SherborneCinemaClient.Programme), page(SherborneCinemaClient.FilmInfo), cinema, today)
}

object SherborneCinemaClient {
  val Programme = "/programme"
  val FilmInfo  = "/film-info"
}
