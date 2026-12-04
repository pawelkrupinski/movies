package services.cinemas.uk

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import services.cinemas.common.{AgeRating, FilmDetail, ScraperParse}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a film's page on Peckhamplex's site (`peckhamplex.london/film/<slug>`, captured 2026-12-04): the info block
 * (format, genre, "Running Time: 2 hours 4 minutes", "Rate: 15 / strong language"), the synopsis, the director and the actors
 * (schema.org `itemprop`s), the large poster and the trailer's YouTube link. It offers no year, country or original title.
 */
object PeckhamplexFilmPage {

  private val Hours   = """(\d+)\s*hours?""".r
  private val Minutes = """(\d+)\s*min""".r

  def parse(html: String): FilmDetail = {
    val page  = Jsoup.parse(html, "https://www.peckhamplex.london/")
    val facts = page.select("div.info p").asScala.flatMap(p => Option(p.selectFirst("b")).map(b => b.text.stripSuffix(":") -> p.ownText.trim)).toMap
    FilmDetail(
      synopsis       = Option(page.selectFirst("div.synopsis p[itemprop=description]")).map(_.wholeText.collapsedSpaces).filter(_.nonEmpty),
      cast           = page.select("[itemprop=actors] [itemprop=name]").asScala.map(_.text.collapsedSpaces).filter(_.nonEmpty).toSeq,
      director       = page.select("[itemprop=director] [itemprop=name]").asScala.map(_.text.collapsedSpaces).filter(_.nonEmpty).toSeq,
      runtimeMinutes = facts.get("Running Time").flatMap(runtime),
      genres         = facts.get("Genre").toSeq.flatMap(ScraperParse.commaItems),
      posterUrl      = Option(page.selectFirst("div.poster img[itemprop=image]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      trailerUrl     = Option(page.selectFirst("[data-rsVideo*=youtube]")).map(_.attr("data-rsVideo")).filter(_.nonEmpty),
      ageRating      = facts.get("Rate").flatMap(_.split("\\s+").headOption).flatMap(AgeRating.normalize))
  }

  private def runtime(text: String): Option[Int] = {
    val total = Hours.findFirstMatchIn(text).map(_.group(1).toInt * 60).getOrElse(0) + Minutes.findFirstMatchIn(text).map(_.group(1).toInt).getOrElse(0)
    Some(total).filter(_ > 0)
  }
}
