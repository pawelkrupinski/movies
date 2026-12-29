package services.cinemas.uk

import java.time.LocalDate
import java.time.format.DateTimeFormatter
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import play.api.libs.json.Json
import JacroAnswerWire.given
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces
import tools.TimeValue

/**
 * Pure parser for a WTW Cinemas venue (`wtwcinemas.co.uk/<town>/`: WordPress with the Jacro cinema plugin on Tapos
 * ticketing, one site path per venue), captured 2026-12-03 evening:
 *
 *  - `whats-on/` prints today's films and carries the venue's cinema id (`<input name="cinema_id">`);
 *  - the plugin's own `wp-admin/admin-ajax.php` answers `action=jacro_filter_result&film_date=moredates&cinema_id=<id>`
 *    (what the page's "All Films, Full Schedule" tab asks) with `{"html": …}`: a `poster-case` per film on sale, with
 *    EVERY day it has screenings on ("Wednesday 16 December 2026", to 2027-08-29 at all four venues) and a
 *    `singlefilmperfs` per screening (time, booking link, room, the icons of what it offers).
 */
object WtwCinemasParser {

  private val Minutes    = """(\d+)\s*min""".r
  private val CinemaId   = "input[name=cinema_id][value]"
  private val DayFormat  = DateTimeFormatter.ofPattern("d MMMM uuuu", Locale.ENGLISH)
  private val Certificate = """filmcerts_uk/([A-Za-z0-9]+)\.png""".r
  private val Formats    = Map("2D" -> "2D", "3D" -> "3D", "Laser Projection" -> "Laser", "Subtitles" -> "Subtitled", "Audio Description Headsets Available" -> "AD")

  /** The venue's Jacro cinema id, from its what's-on page. */
  def cinemaId(html: String): JacroCinemaId =
    Option(Jsoup.parse(html).selectFirst(CinemaId)).map(_.attr("value")).filter(_.nonEmpty).map(JacroCinemaId(_))
      .getOrElse(throw new IllegalStateException("no 'cinema_id' on the WTW what's-on page — the template changed"))

  /** The films with every screening on sale from `today` on, from the full schedule's JSON answer. */
  def films(json: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val html  = Json.parse(json).as[JacroAnswerWire.Answer].html.getOrElse(throw new IllegalStateException("no 'html' in the WTW full-schedule answer — the plugin changed"))
    val cases = Jsoup.parse(html, base).select("div.poster-case").asScala.toSeq
    require(cases.nonEmpty, s"no 'poster-case' in the WTW full schedule of $base — the plugin changed")
    SlotsToMovies.mergeMovies(cases.flatMap(film(_, cinema, today)), _.filmUrl)
  }

  private def film(card: Element, cinema: Cinema, today: LocalDate): Option[CinemaMovie] =
    Option(card.selectFirst("span.poster-title")).map(_.text.collapsedSpaces).filter(_.nonEmpty).map { title =>
      val blurb = Option(card.selectFirst("div.poster-text p")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
      val cut   = blurb.filter(_.endsWith("..."))   // the card cuts a long synopsis at ~170 characters
      CinemaMovie(
        movie     = Movie(title = title, runtimeMinutes = detail(card, "Running Time").flatMap(Minutes.findFirstMatchIn(_)).flatMap(m => m.group(1).nn.toIntOption).filter(_ > 0)), // `.nn`: the group is mandatory
        cinema    = cinema,
        posterUrl = Option(card.selectFirst("img.poster-img[src]")).map(_.attr("src")).filter(_.nonEmpty),
        filmUrl   = Option(card.selectFirst("a.poster-img[href]")).map(_.attr("abs:href")).filter(_.nonEmpty),
        synopsis  = blurb.filter(_ => cut.isEmpty),
        cast      = detail(card, "Starring").toSeq.flatMap(_.split(",").toSeq.map(_.trim).filter(_.nonEmpty)),
        showtimes = showtimes(card, today),
        ageRating = Option(card.selectFirst(".film-certificate img[src]")).flatMap(img => Certificate.findFirstMatchIn(img.attr("src"))).flatMap(m => AgeRating.normalize(m.group(1).nn)), // `.nn`: the group is mandatory
        synopsisExcerpt = cut)
    }

  /** The card's screenings in page order: a day label sets the day of the `singlefilmperfs` that follow it. */
  private def showtimes(card: Element, today: LocalDate): Seq[Showtime] =
    card.select("span.firstdateshow, span.otherdateshow, div.singlefilmperfs").asScala.foldLeft((Option.empty[LocalDate], Vector.empty[Showtime])) {
      case ((_, shown), label) if label.tagName == "span" => (dayOf(label).filter(ScrapeHorizon.includes(today)), shown)
      case ((day, shown), perf)                           => (day, shown ++ day.flatMap(screening(perf, _)))
    }._2

  private def dayOf(label: Element): Option[LocalDate] =
    TimeValue.of(LocalDate.parse(label.ownText.collapsedSpaces, DayFormat))

  /** A screening: none once passed (`past_performance`); a sold-out or otherwise unbookable one is listed without its booking page. */
  private def screening(perf: Element, day: LocalDate): Option[Showtime] =
    Option(perf.selectFirst("div.perfbtn")).filterNot(_.hasClass("past_performance")).flatMap { button =>
      Option(button.selectFirst(".hiddenbox-items li:contains(Start time) span")).flatMap(clock => ScrapeClock.atClock(day, clock.text)).map(start =>
        Showtime(
          dateTime   = start,
          bookingUrl = Option(button.selectFirst("a[href]")).map(_.attr("abs:href")).filter(_.contains("/booknow/")),
          room       = Option(button.selectFirst(".hiddenbox-items li:contains(Screen) span")).map(_.text.trim).filter(_.nonEmpty).map("Screen " + _),
          format     = button.select("ul.hiddenbox-icons li[title]").asScala.toSeq.flatMap(icon => Formats.get(icon.attr("title"))).toList))
    }

  /** A fact of the card's header ("Running Time: 172 minutes"). */
  private def detail(card: Element, label: String): Option[String] =
    card.select(".running-time li").asScala.find(_.text.startsWith(label)).map(_.ownText.trim).filter(_.nonEmpty)
}
