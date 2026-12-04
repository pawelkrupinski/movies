package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * A venue on the Diary programme software (`data/uk/roster.json` primary `diaryProgramme`: the Star and Shadow Cinema,
 * Newcastle, `https://starandshadow.org.uk`, and the Cube Microplex, Bristol, `https://www.cubecinema.com`): the
 * programme's film view lists every film event it has (months ahead), and each event's page holds EVERY day and time of it,
 * its credits line, synopsis, poster and booking link ([[DiaryProgrammeParser]]).
 * A scrape is one listing request and one for each film event (about 30 and 15), never one per day. Booking links point at
 * TicketSource, which is kept as the booking URL and never fetched.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class DiaryProgrammeClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    DiaryProgrammeParser.eventPaths(page(DiaryProgrammeClient.FilmView)).flatMap(path => DiaryProgrammeParser.film(page(path), base + path, cinema, today))
}

object DiaryProgrammeClient {
  /** The programme filtered to its film events: every one, past the 7-day window of the RSS feed. */
  val FilmView = "/programme/view/film/"
}
