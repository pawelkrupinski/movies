package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * The Red Carpet Cinema & Cafe Bar, Barton Marina, read off its own site (`data/uk/roster.json` primary `redCarpetBarton`,
 * `https://redcarpetcinema.co.uk`): the Now Booking page names every film by its id and each film's page lists every day it plays, to the end of
 * the booked weeks, with its certificate, running time, cast, format, synopsis and trailer ([[RedCarpetBartonParser]]). A scrape is that page
 * and one request for each id it names (the site's week-by-week times page needs a form post for each week, and this reads the same days
 * from the film pages), never a request for a day. Ids that are no film (opening hours, classes) are read and left out.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class RedCarpetBartonClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    RedCarpetBartonParser.filmIds(page("/FilmSearch.aspx")).flatMap { id =>
      val path = s"/FilmDetail.aspx?ID=$id"
      RedCarpetBartonParser.film(page(path), base + path, cinema, today)
    }
}
