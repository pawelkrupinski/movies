package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{CinemaScraper, DetailEnricher, DetailFetchOutcome, FilmDetail}
import tools.{HttpFetch, HttpRead}

/**
 * One cinema of WTW Cinemas, read off its own site (`data/uk/roster.json` primary `wtwCinemas`, the venue's base URL
 * `https://wtwcinemas.co.uk/<town>`). The site's what's-on page prints today and the venue's cinema id; the plugin's
 * `admin-ajax.php` then answers the "Full Schedule" tab's own question, a card per film with EVERY day it has screenings
 * on, to 2027-08-29 at all four venues (2026-12-03). So a venue is TWO requests ([[WtwCinemasParser]]), never one per day
 * or per film; the coming-soon and event-cinema pages list only films this schedule already holds or that have nothing on sale.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class WtwCinemasClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) with DetailEnricher {

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val id = WtwCinemasParser.cinemaId(page("/whats-on/"))
    WtwCinemasParser.films(HttpRead.postPage(http, s"$base/wp-admin/admin-ajax.php", WtwCinemasClient.fullSchedule(id), "application/x-www-form-urlencoded"), base, cinema, today)
  }

  // ── deferred detail: the film page's director, trailer and whole synopsis, which the schedule's cards lack ──

  /** One group a venue: a film page is the venue's own. */
  override val detailGroup: String = s"wtw-cinemas|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`, the film page ([[JacroFilmPage]]). A ref off the venue's own site (the flicks.co.uk link
   *  a listing kept from the retired source) has no detail: an empty one, not a request that cannot say anything. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    if (CinemaScraper.hostsOf(ref) != scrapeHosts) Some(FilmDetail())
    else DetailFetchOutcome.page(http, ref).map(JacroFilmPage.parse)
}

object WtwCinemasClient {
  /** The plugin's request for a venue's full schedule: every film on sale, every day. */
  def fullSchedule(cinemaId: String): String = s"action=jacro_filter_result&film_date=moredates&film_type=Now%20Showing&cinema_id=$cinemaId"
}
