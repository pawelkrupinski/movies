package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Festival Drayton Centre, Market Drayton, read off its own site (`data/uk/roster.json` primary `festivalDrayton`,
 * `https://www.festivaldraytoncentre.com`): the cinema page lists every film in date order and each film's page is its performances, certificate,
 * cast, synopsis, poster and trailer ([[FestivalDraytonParser]]). A scrape is the cinema page and one request for each film it links (a film page
 * carries its own days, so there is no cheaper read), never a request for a day. The centre's live and satellite events are other pages, not films.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class FestivalDraytonClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    FestivalDraytonParser.filmLinks(page("/whatson/cinema/")).flatMap { link =>
      val path = s"/whatson/cinema/$link"
      FestivalDraytonParser.film(page(path), base + path, cinema, today)
    }
}
