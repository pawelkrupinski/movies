package services.cinemas.uk

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import services.cinemas.common.{FilmDetail, ScraperParse}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a film's page on a Scott Cinemas site (`<town>.scottcinemas.co.uk/film/<slug>`; the site as rebuilt on
 * 2026-12-09, captured 2026-12-12). Beside the film's showings it states what the listing lacks: the whole synopsis
 * (`p.film-overview`), the running time and the genres (`p.film-meta`'s items: "109 mins", "Adventure, Animation"), the cast
 * and the director (`dl.film-people`), and the trailer, in the `og:video` meta (a YouTube embed URL) a film with a trailer
 * carries. It names no year, country or original title. The page answers the same for a film at any of the chain's venues.
 */
object ScottFilmPage {

  private val Minutes = """(\d+)\s*mins?""".r

  def parse(html: String): FilmDetail = {
    val page   = Jsoup.parse(html)
    val meta   = page.select("p.film-meta span.meta-item").asScala.toSeq.map(_.text.collapsedSpaces).filter(_.nonEmpty)
    val people = page.select("dl.film-people dt").asScala.toSeq.flatMap(dt => Option(dt.nextElementSibling).filter(_.tagName == "dd").map(dt.text.trim -> _.text.collapsedSpaces)).toMap
    FilmDetail(
      synopsis       = Option(page.selectFirst("p.film-overview")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
      cast           = ScraperParse.labelledItems(people, "Starring"),
      director       = ScraperParse.labelledItems(people, "Director"),
      runtimeMinutes = meta.collectFirst { case Minutes(minutes) => minutes.nn.toIntOption }.flatten.filter(_ > 0), // `.nn`: the bound group is mandatory
      genres         = meta.filterNot(Minutes.matches).flatMap(ScraperParse.commaItems),
      trailerUrl     = Option(page.selectFirst("meta[property=og:video]")).map(_.attr("content").trim).filter(_.nonEmpty))
  }
}
