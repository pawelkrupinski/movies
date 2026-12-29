package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScraperParse}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of An Lanntair's On Screen events (Stornoway, Isle of Lewis; a WordPress site, captured 2026-12-07). The category page lists
 * every event with a link to its page ([[eventLinks]]); an event page is one film: its title, a date line ("Thur 17 Dec", "Tue 22 & Wed 23
 * Dec"), the performances (a line for each, either a day and a time, "Friday 8th January, 8pm", or only the time, "7pm", when the date line
 * is the one day), notes beside them ("Japanese with subtitles"), "BBFC rating", "Duration", the synopsis and a "Directed by:" line, a poster
 * and a trailer, and a booking link into the venue's ticket site that serves every performance. The days print no year, so each is placed in
 * the year its weekday falls in ([[UkPrintedDay]]); a time-only line under a date line of several days names no day, so it is left out.
 */
object AnLanntairStornowayParser {

  private val EventPage = """.*/events/event/[^/]+/""".r
  private val Directed = """(?i)^Directed by:\s*(.+)$""".r

  /** The category page's event links, once each, in page order. */
  def eventLinks(html: String, base: String): Seq[String] =
    Jsoup.parse(html, base + "/").select("li a[href*=/events/event/]").asScala.toSeq.map(_.attr("abs:href")).filter(EventPage.matches).distinct

  /** One event page as the film it shows, none when no performance is left. */
  def film(html: String, pageUrl: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val page         = Jsoup.parse(html, pageUrl)
    val performances = page.select("li.performances p").asScala.toSeq.map(_.text.plain).filter(_.nonEmpty)
    val dateLine     = Option(page.selectFirst("p.date")).map(_.text.plain).getOrElse("")
    val booking      = Option(page.selectFirst("a.booking-link")).map(_.attr("abs:href")).filter(_.nonEmpty)
    val notes        = performances.filter(line => UkPrintedTime.first(line).isEmpty && !line.startsWith("Age Guidance"))
    val showtimes    = performances.flatMap(showing(_, dateLine, today)).filter(at => ScrapeHorizon.includes(today)(at.toLocalDate)).distinct.sorted
      .map(Showtime(_, booking, None, notes.toList))
    val paragraphs   = page.select("div.main-content-column > p").asScala.toSeq.map(_.text.plain).filter(_.nonEmpty)
    val title        = Option(page.selectFirst("div.page-heading h1")).map(_.text.plain).filter(_.nonEmpty)
    for title <- title if showtimes.nonEmpty yield CinemaMovie(
      movie      = Movie(title = title, runtimeMinutes = fact(page, "Duration").flatMap(_.hoursAndMinutes)),
      cinema     = cinema,
      posterUrl  = Option(page.selectFirst("div.main-content-column img.wp-post-image")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl    = Some(pageUrl),
      synopsis   = Some(paragraphs.filter(Directed.findFirstIn(_).isEmpty).mkString("\n\n")).filter(_.nonEmpty),
      director   = paragraphs.collectFirst { case Directed(names) => ScraperParse.creditItems(names.nn) }.getOrElse(Nil), // `.nn`: the bound group is mandatory
      showtimes  = showtimes,
      trailerUrl = Option(page.selectFirst("div.main-content-column iframe[src*=youtube]")).map(_.attr("abs:src")).flatMap(ScraperParse.canonicalTrailer),
      ageRating  = fact(page, "BBFC rating").flatMap(AgeRating.normalize))
  }

  private def fact(page: Element, label: String): Option[String] =
    page.select("ul.metadata li").asScala.find(_.selectFirst("h2").text.plain.stripSuffix(":").trim == label).map(_.ownText.plain).filter(_.nonEmpty)

  /** A performance line's showing: its own day (or, with only a time, the date line's one day) and its time. */
  private def showing(line: String, dateLine: String, today: LocalDate): Option[LocalDateTime] =
    UkPrintedDay.spokenSlot(line, today)
      .orElse(for
        date <- Option(dateLine).filter(isOneDay).flatMap(UkPrintedDay.Pattern.findFirstMatchIn).flatMap(UkPrintedDay.date(_, today))
        time <- UkPrintedTime.first(line)
      yield date.atTime(time))

  /** A date line that is one printed day and nothing else ("Thur 17 Dec"). */
  private def isOneDay(dateLine: String): Boolean =
    UkPrintedDay.Pattern.findFirstMatchIn(dateLine).exists(day => day.start == 0 && day.end == dateLine.length)
}
