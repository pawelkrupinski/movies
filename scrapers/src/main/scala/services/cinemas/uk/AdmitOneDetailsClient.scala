package services.cinemas.uk

import java.nio.charset.Charset
import java.time.{Instant, LocalDate}

import models.*
import tools.{HttpFetch, HttpRead}

/**
 * A venue on the newer Admit One site template (`data/uk/roster.json` primary `admitOneDetails`, the venue's origin:
 * Brunswick Moviebowl Londonderry; [[AdmitOneDetailsParser]]). The home page names the films and each film's `details` page lists
 * every day it has: 1 + N requests (28 films, 2026-12-05), never one for a day (the page's own day filter is an AJAX request a day
 * the details pages make unnecessary).
 *
 * flicks.co.uk, this venue's only source until now, is retired. A failure throws, the scrape fails and the venue keeps its last
 * listing.
 */
class AdmitOneDetailsClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    AdmitOneDetailsParser.filmCodes(decoded(base + "/")).flatMap { code =>
      val url = AdmitOneDetailsClient.detailsUrl(base, code)
      AdmitOneDetailsParser.film(decoded(url), url, cinema, today)
    }

  /** The page as Admit One serves it: windows-1252. */
  private def decoded(url: String): String = new String(HttpRead.pageBytes(http, url), AdmitOneDetailsClient.Charset)
}

object AdmitOneDetailsClient {
  private val Charset: Charset = java.nio.charset.Charset.forName("windows-1252")

  def detailsUrl(base: String, code: String): String = s"$base/details/?eventCode=$code"
}
