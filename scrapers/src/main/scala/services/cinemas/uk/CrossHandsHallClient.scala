package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Cross Hands Hall & Cinema (Carmarthenshire), read off its own Squarespace site (`data/uk/roster.json` primary `crossHandsHall`,
 * `https://crosshandshallandcinema.co.uk`): the films shop's `?format=json` answer is every film with its days, certificate, running
 * time, synopsis and poster ([[CrossHandsHallParser]]), so a scrape is that one request. Its tickets are sold on each film's product
 * page, the booking link, never fetched.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class CrossHandsHallClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    CrossHandsHallParser.films(page("/store/films" + SquarespaceCinemaClient.JsonFormat), base, cinema, today)
}
