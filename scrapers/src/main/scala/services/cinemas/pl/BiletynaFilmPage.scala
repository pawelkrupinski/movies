package services.cinemas.pl

import org.jsoup.Jsoup
import play.api.libs.json.JsValue
import services.cinemas.common.{FilmDetail, ScraperParse}
import tools.JsonLdNodes
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a film's page on biletyna.pl (`/film/<slug>`): one page per film, the same whichever of the platform's
 * venues shows it. Its JSON-LD `PerformingGroup` states the synopsis (`description`, with HTML entities), the poster
 * (`image`) and a promo video (`subjectOf`, a YouTube link). The page states no director, cast, runtime, year, genre,
 * country or age rating (checked 2026-12-12 on three pages), and its review and events lists are not film facts.
 */
object BiletynaFilmPage {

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
