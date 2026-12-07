package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{FilmDetail, SlotsToMovies}
import tools.HttpFetch

/**
 * Broadway Cinema & Theatre, Letchworth, read off its own site (`data/uk/roster.json` primary `broadwayLetchworth`,
 * `https://www.broadway-letchworth.com`). The `/cinema/whats-on/` page shows one day but its date list names every day with a screening
 * (programmed a week or two ahead, 2026-12-07), and each has a page of its own: the scrape is that page and one request for each OTHER day of
 * the list within [[services.cinemas.common.ScrapeHorizon]], never a blind day-by-day walk ([[BroadwayLetchworthParser]]). A film's own page
 * adds the full synopsis, running time and trailer; it is read once a film by the detail enrichment ([[fetchFilmDetail]]), not by the scrape.
 *
 * A failure throws, the scrape fails and the venue keeps its last listing.
 */
class BroadwayLetchworthClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteDetailClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val home    = page("/cinema/whats-on/")
    val shown   = BroadwayLetchworthParser.shownDay(home, today)
    val asked   = BroadwayLetchworthParser.daysToAsk(BroadwayLetchworthParser.calendar(home), shown, today).map(day => day -> page(BroadwayLetchworthParser.dayPath(day)))
    asked.foreach { case (day, html) => require(BroadwayLetchworthParser.shownDay(html, today) == day, s"the Broadway page asked for $day prints another day") }
    val read = ((shown, home) +: asked).flatMap { case (day, html) => BroadwayLetchworthParser.films(html, base, cinema, day, today) }
    SlotsToMovies.mergeMovies(read, _.movie.title)
  }

  override val detailGroup: String = s"broadway-letchworth|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`; a ref off the venue's own site has no detail ([[OriginSiteClient.ownSiteDetail]]). */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] = ownSiteDetail(ref)(BroadwayLetchworthParser.detail)
}
