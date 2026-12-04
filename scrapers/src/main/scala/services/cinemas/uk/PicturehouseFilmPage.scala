package services.cinemas.uk

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, FilmDetail}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a film's page on picturehouses.com (`/movie-details/<cinema>/<film id>/<slug>`): the synopsis
 * (`div.synopsisDiv`: HTML paragraphs) and a `div.directorDiv` of `ul`s, a label then its value — Director, Starring, Release Date,
 * Certificate. The page is the same for every cinema and every slug (checked live 2026-12-04), so it is read once per
 * film for the whole chain ([[PicturehouseClient.filmUrl]]).
 *
 * It states no runtime, genre, country or original title. Its "Release Date" is the UK release of THIS booking
 * (All the President's Men, 1976, "16 Nov 2025"; Dune: Part Two's re-release), never the film's year, so it is not read.
 */
object PicturehouseFilmPage {

  def parse(html: String): FilmDetail = {
    val page  = Jsoup.parse(html)
    val facts = page.select("div.directorDiv ul").asScala.flatMap(fact).toMap
    FilmDetail(
      synopsis  = Option(page.selectFirst("div.synopsisDiv")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
      director  = facts.get("Director").toSeq.flatMap(people),
      cast      = facts.get("Starring").toSeq.flatMap(people),
      ageRating = facts.get("Certificate").flatMap(AgeRating.normalize))
  }

  /** A `<ul><li class="directorInner">Label :</li><li>value</li></ul>`. */
  private def fact(row: Element): Option[(String, String)] = {
    val cells = row.select("> li").asScala.toSeq
    for {
      label <- cells.headOption.map(_.text.stripSuffix(":").trim.stripSuffix(":").trim)
      value <- cells.lift(1).map(_.text.collapsedSpaces).filter(_.nonEmpty)
    } yield label -> value
  }

  private def people(list: String): Seq[String] = list.split(",").toSeq.map(_.collapsedSpaces).filter(_.nonEmpty)
}
