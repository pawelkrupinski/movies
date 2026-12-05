package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * One cinema on its own Jacro-plugin site (`data/uk/roster.json` primary `jacroSite`, the venue's home URL: East Coast
 * Cinema Lowestoft, Strand Arts Centre Belfast, The Avenue Minehead; [[JacroSiteParser]]). A venue is its home page (the
 * cinema id and the plugin's AJAX address), the plugin's full-schedule answer (every film on sale) and the page of each of
 * those films, which lists every screening the film has and the facts the cards lack ([[JacroFilmPage.film]]): 2 + N
 * requests, never one for a day.
 *
 * flicks.co.uk, these venues' only source until now, is retired. A failure throws, the scrape fails and the venue keeps its
 * last listing.
 */
class JacroSiteClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val home    = page("/")
    val answer  = HttpRead.postPage(http, JacroSiteParser.ajaxUrl(home), WtwCinemasClient.fullSchedule(WtwCinemasParser.cinemaId(home)), "application/x-www-form-urlencoded")
    JacroSiteParser.filmUrls(answer).flatMap(url => JacroFilmPage.film(HttpRead.page(http, url), url, cinema, today))
  }
}
