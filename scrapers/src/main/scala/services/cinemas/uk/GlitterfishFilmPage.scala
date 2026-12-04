package services.cinemas.uk

import scala.jdk.CollectionConverters.*

import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.FilmDetail
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a film's page on a Glitterfish cinema site (The Light's `<town>.thelight.co.uk/<film>.html`, Parkway's
 * `<town>.parkwaycinemas.co.uk/<film>`: the same platform). The synopsis is the paragraphs just before the facts, which are
 * a `dl` each (`dt` the label, `dd` a `span.nowrap` per value) in `div.tags` (The Light) or `article.details` (Parkway):
 * Director, Duration ("2 hours 38 minutes"), Cast, Genre. The trailer's YouTube id is in the script that plays it
 * (`Glitterfish.Video.YouTube.playYouTubeFullScreen({… videoId: "…"})`).
 *
 * The page states no year, country or certificate (the miniguide has the certificate).
 */
object GlitterfishFilmPage {

  private val Hours   = """(\d+)\s*hours?""".r
  private val Minutes = """(\d+)\s*min""".r
  private val VideoId = """videoId:\s*['"]([^'"]+)['"]""".r

  def parse(html: String): FilmDetail = {
    val page    = Jsoup.parse(html)
    val details = Option(page.selectFirst("div.tags, article.details"))
    val facts   = details.toSeq.flatMap(_.select("dl").asScala).flatMap(fact).toMap
    FilmDetail(
      synopsis       = details.flatMap(synopsis),
      director       = facts.getOrElse("Director", Nil),
      cast           = facts.getOrElse("Cast", Nil),
      genres         = facts.getOrElse("Genre", Nil),
      runtimeMinutes = facts.get("Duration").flatMap(_.headOption).flatMap(minutes),
      trailerUrl     = VideoId.findFirstMatchIn(html).map(id => s"https://www.youtube.com/watch?v=${id.group(1)}"))
  }

  /** A `<dl><dt>Label</dt><dd><span class="nowrap">value</span>, …</dd></dl>`: the label and each value. */
  private def fact(list: Element): Option[(String, Seq[String])] =
    for {
      label  <- Option(list.selectFirst("dt")).map(_.text.trim).filter(_.nonEmpty)
      values  = list.select("dd span.nowrap").asScala.toSeq.map(_.text.collapsedSpaces).filter(_.nonEmpty)
      if values.nonEmpty
    } yield label -> values

  /** The paragraphs of the element before the facts: the film's own text. */
  private def synopsis(details: Element): Option[String] =
    Option(details.previousElementSibling).map(_.select("p").asScala.map(_.text.collapsedSpaces).filter(_.nonEmpty).mkString("\n\n"))
      .filter(_.nonEmpty)

  /** "2 hours 38 minutes", "1 hour 13 minutes", "45 minutes". */
  private def minutes(duration: String): Option[Int] = {
    val hours = Hours.findFirstMatchIn(duration).map(_.group(1).toInt).getOrElse(0)
    val rest  = Minutes.findFirstMatchIn(duration).map(_.group(1).toInt).getOrElse(0)
    Some(hours * 60 + rest).filter(_ > 0)
  }
}
