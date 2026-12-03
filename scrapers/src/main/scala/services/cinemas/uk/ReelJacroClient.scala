package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * One cinema of Reel Cinemas' Jacro sites, read off its own site (`data/uk/roster.json` primary `reelJacro`, the venue's
 * base URL `https://reelcinemas.co.uk/<town>`). The site prints a three-week window ([[ReelJacroParser]]) but sells event
 * cinema (RBO, NT Live, André Rieu) and the next releases months beyond it (to 2027-08-29, 2026-12-03), so the programme is:
 *
 *  - `whatson/` (the window) and `comingsoon/` (every film with screenings on sale that is not yet released, three of
 *    its screenings each): two requests;
 *  - the film's own page, which lists every screening it has, for each film of the window (it may run on past it) and
 *    each coming-soon film whose card is full: ~20 more requests a venue. A coming-soon film with fewer than three
 *    screenings has them all on its card.
 *
 * Never a request per day: no day is asked for alone, the site answers a whole film.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). The sites answered a
 * direct fetch (2026-12-03), so the client rides the shared direct route; a failure throws, the scrape fails and the
 * venue keeps its last listing.
 */
class ReelJacroClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val window   = ReelJacroParser.whatsOn(page("/whatson/"), base, cinema, today)
    val upcoming = ReelJacroParser.comingSoon(page("/comingsoon/"), base, cinema, today)
    val read     = ReelJacroParser.pagesToRead(window, upcoming).flatMap(film => film.filmUrl.map(url => ReelJacroParser.withFilmPage(film, HttpRead.page(http, url), today)))
    ReelJacroParser.merge(window ++ read ++ upcoming.map(_.film))
  }
}
