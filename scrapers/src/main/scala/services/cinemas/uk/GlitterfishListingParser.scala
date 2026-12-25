package services.cinemas.uk

import com.fasterxml.jackson.core.JsonFactory
import com.fasterxml.jackson.databind.{JsonNode, ObjectMapper}
import org.jsoup.Jsoup
import play.api.libs.json.{Json, Reads}
import services.cinemas.uk.GlitterfishWire.*

import scala.jdk.CollectionConverters.*

/**
 * Pure reader of the pages of a Glitterfish cinema site that name films the miniguide script does not carry: the
 * miniguide holds only a rolling window (The Light a fortnight, Parkway a week), while the venue sells screenings of its
 * event cinema (opera, ballet, NT Live) and Christmas programme months ahead. Every reader returns film objects of the
 * miniguide's own shape (`Url`, `Title`, `Cert`, `Runtime`, `Dates`) for [[GlitterfishGuideParser]].
 *
 *  - Parkway's `/film/` and `/film/coming-soon/` print the guide as one array,
 *    `new Glitterfish.Cinema.Guide({ … data: [{"Url":…,"Title":…,"Dates":[…]}, …] })`, every date a film has.
 *  - The Light's `/cinema/comingsoon` prints a block per film (`div.prog`: title and page link, `3h 25m | CTBA`, then a
 *    `ScheduleBrowser({selector: '#prog-N', data:[<its dates>]})`), and each film page prints the same `ScheduleBrowser`
 *    with all the film's dates. That listing leaves out some films that have a date past the miniguide's window (2026-12-03:
 *    The Nightmare Before Christmas, 24 Dec), so a film page is the film's whole truth.
 */
object GlitterfishListingParser {

  /** Parkway's guide array: every film the page prints, with its dates. */
  def parkwayFilms(html: String): Seq[Film] = {
    require(html.contains("Glitterfish.Cinema.Guide("), "not a Parkway film listing — the page changed")
    arrayAfter[Film](html, "Glitterfish.Cinema.Guide(").getOrElse(Nil)
  }

  /** The Light's coming-soon blocks as miniguide-shaped films, a block without dates carrying an empty `Dates`. */
  def lightFilms(html: String): Seq[Film] = {
    val blocks = Jsoup.parse(html).select("div.prog").asScala.toSeq
    require(blocks.isEmpty || html.contains("ScheduleBrowser("), "not a Light film listing — the page changed")
    blocks.flatMap { block =>
      Option(block.select("div.synopsis h2 a").first).map { anchor =>
        val (runtime, cert) = block.select("p.runtime").text.split("\\|", 2).map(_.trim).toSeq match {
          case Seq(runtime, cert) => (runtime, cert)
          case other              => (other.headOption.getOrElse(""), "")
        }
        Film(
          url     = Some(anchor.attr("href")),
          title   = Some(anchor.text),
          runtime = Some(runtime),
          cert    = Some(cert),
          dates   = datesOf(block.select("script").html)
        )
      }
    }
  }

  /** A film of the miniguide with the dates its own page prints: the page lists every date the film has. */
  def withPageDates(film: Film, filmPage: String): Film =
    film.copy(dates = datesOf(filmPage))

  private def datesOf(text: String): Seq[Date] = arrayAfter[Date](text, "ScheduleBrowser(").getOrElse(Nil)

  /** The JSON array printed as `data: [` after `marker`: the first value Jackson reads from the bracket, whatever follows.
   *  `readTree` is typed: its `T <: TreeNode` left to inference is Nothing, and coverage's instrumentation then casts the
   *  tree to Nothing (a ClassCastException under scripts/coverage-report). */
  private def arrayAfter[A: Reads](text: String, marker: String): Option[Seq[A]] = {
    val data = Some(text.indexOf(marker)).filter(_ >= 0).map(text.indexOf("data:", _)).filter(_ >= 0)
    data.flatMap(at => Some(text.indexOf('[', at)).filter(_ >= 0)).map { from =>
      Json.parse(Mapper.readTree[JsonNode](Factory.createParser(text.substring(from))).toString).as[Seq[A]]
    }
  }

  private val Factory = new JsonFactory()
  private val Mapper  = new ObjectMapper(Factory)
}
