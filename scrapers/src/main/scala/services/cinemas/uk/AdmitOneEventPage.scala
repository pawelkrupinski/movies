package services.cinemas.uk

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.FilmDetail
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a film's event page on an Admit One venue's own site (`/event/<id>`, `/<town>/event/<id>/<slug>`):
 * a `<p>Running time: 105 mins</p>` (its label a `b` or a plain span) and a `<p><b>Label:</b> value</p>` per other fact the venue filled in — Genre, Directed by, Cast or Starring,
 * Release Date, Rating Advice — and the synopsis as the first plain paragraph after them. Which facts a page has
 * varies by venue and film: Arc's pages state only a running time and a synopsis, Movie House's add genre and cast,
 * Genesis's add the director too.
 *
 * "Release Date" is not read: it is the booking's own (Genesis's "It's A Wonderful Life - 80th Anniversary", a 1946 film, says
 * 11/12/2026), never the film's year.
 */
object AdmitOneEventPage {

  private val Runtime = """Running time:\s*(\d+)""".r
  private val Synopsis = 40

  def parse(html: String): FilmDetail = {
    val page  = Jsoup.parse(html)
    val facts = page.select("p:has(> b)").asScala.flatMap(fact).toList.groupBy(_._1).view.mapValues(_.head._2)
    FilmDetail(
      synopsis       = synopsis(page),
      director       = facts.get("Directed by").toSeq.flatMap(people),
      cast           = facts.get("Cast").orElse(facts.get("Starring")).toSeq.flatMap(people),
      genres         = facts.get("Genre").toSeq.flatMap(people),
      runtimeMinutes = Runtime.findFirstMatchIn(page.text).map(_.group(1).toInt).filter(_ > 0))
  }

  /** A `<p><b>Label:</b> value</p>`, the label without its colon. */
  private def fact(row: Element): Option[(String, String)] =
    for {
      label <- Option(row.selectFirst("> b")).map(_.text.trim.stripSuffix(":").trim).filter(_.nonEmpty)
      value  = row.text.collapsedSpaces.stripPrefix(row.selectFirst("> b").text.collapsedSpaces).trim
      if value.nonEmpty
    } yield label -> value

  /** The first plain paragraph (no bold label, no image) of a sentence's length after the running time's. */
  private def synopsis(page: org.jsoup.nodes.Document): Option[String] = {
    val paragraphs = page.select("p").asScala.toSeq
    paragraphs.dropWhile(p => !p.text.contains("Running time")).drop(1)
      .find(p => p.select("b, img").isEmpty && p.text.collapsedSpaces.length >= Synopsis)
      .map(_.text.collapsedSpaces)
  }

  private def people(list: String): Seq[String] = list.split(",").toSeq.map(_.collapsedSpaces).filter(_.nonEmpty)
}
