package services.cinemas.uk

import scala.jdk.CollectionConverters.*
import scala.util.Try

import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{AgeRating, FilmDetail}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a film's page on a Jacro-platform cinema site (Reel's `reelcinemas.co.uk/<town>/film/<id>/<slug>/`, WTW's
 * `wtwcinemas.co.uk/<town>/film/<id>/<slug>`: the Jacro WordPress cinema plugin on Tapos ticketing). Both print the same
 * block: `ul.movie-info` of `<li>`s, a label in an `i` (Reel) or a `strong` (WTW) then the value — Directed by, Starring,
 * Rating (Reel), Running time, Genre (Reel) — the synopsis in `div.plot`, and a YouTube trailer (an `iframe` or the
 * `a#trailerbtn` link). A film states the facts the venue filled in.
 *
 * The page states no year, country or original title.
 */
object JacroFilmPage {

  private val Minutes = """(\d+)\s*min""".r

  def parse(html: String): FilmDetail = {
    val page  = Jsoup.parse(html)
    val facts = page.select("ul.movie-info li").asScala.flatMap(fact).toMap
    FilmDetail(
      synopsis       = synopsis(page),
      director       = facts.get("Directed by").toSeq.flatMap(people),
      cast           = facts.get("Starring").toSeq.flatMap(people),
      genres         = facts.get("Genre").toSeq.flatMap(people),
      runtimeMinutes = facts.get("Running time").flatMap(minutes),
      ageRating      = facts.get("Rating").flatMap(AgeRating.normalize),
      trailerUrl     = trailer(page))
  }

  /** A `<li><i>Label</i> value</li>` or `<li><strong>Label:</strong> value</li>`. */
  private def fact(item: Element): Option[(String, String)] =
    for {
      label <- Option(item.selectFirst("i, strong")).map(_.text.trim.stripSuffix(":").trim).filter(_.nonEmpty)
      value  = item.ownText.collapsedSpaces
      if value.nonEmpty
    } yield label -> value

  /** The plot's text without the facts list a Reel page nests in it. */
  private def synopsis(page: Document): Option[String] =
    Option(page.selectFirst("div.plot")).map { plot =>
      val prose = plot.clone()
      prose.select("ul").remove()
      prose.text.collapsedSpaces
    }.filter(_.nonEmpty)

  private def trailer(page: Document): Option[String] =
    Option(page.selectFirst("iframe[src*=youtube.com/embed], a[href*=youtube.com/embed]"))
      .map(link => if (link.tagName == "iframe") link.attr("src") else link.attr("href")).map(_.trim).filter(_.nonEmpty)

  private def people(list: String): Seq[String] = list.split(",").toSeq.map(_.collapsedSpaces).filter(_.nonEmpty)

  private def minutes(text: String): Option[Int] = Minutes.findFirstMatchIn(text).flatMap(m => Try(m.group(1).toInt).toOption).filter(_ > 0)
}
