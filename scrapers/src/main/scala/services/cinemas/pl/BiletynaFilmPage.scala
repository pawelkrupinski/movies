package services.cinemas.pl

import org.jsoup.Jsoup
import play.api.libs.json.JsValue
import services.cinemas.common.{DetailFetchOutcome, FilmDetail, ScraperParse}
import tools.{HttpFetch, JsonLdNodes}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a film's page on biletyna.pl (`/film/<slug>`): one page per film, the same whichever of the platform's
 * venues shows it. Its JSON-LD `PerformingGroup` states the synopsis (`description`, with HTML entities), the poster
 * (`image`) and a promo video (`subjectOf`, a YouTube link). The page states no director, cast, runtime, year, genre,
 * country or age rating (checked 2026-12-12 on three pages), and its review and events lists are not film facts.
 */
object BiletynaFilmPage {
  val DetailGroup = "biletyna"
  val Prefix      = "https://biletyna.pl/film/"

  /** One film's page read through `pages` and parsed: none on a transient failure (retried), a page the site no longer
   *  has is a 404 that escapes, so the film is stamped gone ([[DetailFetchOutcome.page]]). */
  def read(pages: HttpFetch, ref: String): Option[FilmDetail] = DetailFetchOutcome.page(pages, ref).map(parse)

  def parse(html: String): FilmDetail =
    JsonLdNodes.of(html).ofType("PerformingGroup").headOption.fold(FilmDetail())(group =>
      FilmDetail(
        synopsis   = text(group \ "description").map(raw => Jsoup.parseBodyFragment(raw).text.collapsedSpaces).filter(_.nonEmpty),
        posterUrl  = text(group \ "image"),
        trailerUrl = text(group \ "subjectOf" \ "url").flatMap(ScraperParse.canonicalTrailer)))

  private def text(value: play.api.libs.json.JsLookupResult): Option[String] =
    value.asOpt[String].map(_.trim).filter(_.nonEmpty)

  /** The film's page without the booking's `?eid=<event>#opis`: the one URL every venue's screenings of it share. */
  def pageOf(link: String): String = link.takeWhile(c => c != '?' && c != '#')
}
