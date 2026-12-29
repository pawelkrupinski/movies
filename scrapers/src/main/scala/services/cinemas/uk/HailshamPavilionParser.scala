package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeDates, ScraperParse}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}
import tools.RegexText.rx

/**
 * Pure reading of the Hailsham Pavilion's own site (a WordPress theme, captured 2026-12-06). The home page lists the programme a
 * page at a time (`?et_blog` pages, followed by their "next" link): a card a film, concert, live act or talk, each with its category
 * ("Movies", "Event Cinema", "Film Club" are screenings; "Live Events" are not), its dates and, for a day with one time, that time.
 * A run of days ("8th December - 10th December 2026") prints no times: its event page links the venue's Ticket Tailor page, which
 * does ([[TicketTailorPages]]). An event page is the film's: header (dates, year, running time, certificate), synopsis, poster,
 * "Starring", "Director(s)", categories and trailer.
 *
 * The header's year ("2026 | Duration: ...") is not labelled and is printed for a re-release as for a new film (Ghosts: The
 * Possession of Button House is from 2018), so it is only [[Movie.releaseYearUpperBound]].
 */
object HailshamPavilionParser {

  private val Screenings = Set("Movies", "Event Cinema", "Film Club")

  /** One card of the programme. */
  final case class Card(url: String, title: String)

  /** The cards of a programme page that are screenings, and the page after it, if there is one. */
  def cards(html: String): Seq[Card] =
    Jsoup.parse(html).select("article.et_pb_post").asScala.toSeq.flatMap { card =>
      val categories = card.select("p.post-meta a").asScala.map(_.text.plain).toSet
      for
        link <- Option(card.selectFirst("h2 a[href*=/events/]")).toSeq
        if categories.exists(Screenings.contains)
      yield Card(link.attr("href"), link.text.plain)
    }

  def nextPage(html: String): Option[String] =
    Option(Jsoup.parse(html).selectFirst(".wp-pagenavi a.nextpostslink")).map(_.attr("href")).filter(_.nonEmpty)

  /** What an event page says: the film as the page bills it, its details and when it shows (when the page itself says: one day and time). */
  final case class EventPage(
    billing:     Billing,
    detail:      CinemaMovie => CinemaMovie,
    bookingPage: Option[String],
    own:         Option[LocalDateTime]
  )

  /** A title as the venue bills it, with the screening's formats taken out of it. */
  final case class Billing(title: String, formats: List[String])

  private val Dash       = """^(.*?)\s+[–-]\s+(.*)$""".r
  private val Presenter  = """^(.*?),\s*Presented by .*$""".r
  private val DayText    = """(\d{1,2})(?:st|nd|rd|th)?\s+([A-Za-z]{3,9})\s+(\d{4})""".r
  private val SingleDay  = rx"""(?i)^\s*(\d{1,2}(?:st|nd|rd|th)?\s+[A-Za-z]{3,9}\s+\d{4})\s*\|\s*${ScrapeClock.ClockParts}\s*([ap]m)\s*$$"""
  private val Header     = """(?:((?:19|20)\d\d)\s*\|\s*)?Duration:\s*(.*)""".r
  private val TicketPage = """https://www\.tickettailor\.com/events/[^/]+/\d+/select-date""".r

  def billing(raw: String): Billing = {
    val title = raw.plain
    title match {
      case Dash(film, note) if note.nn.contains("Relaxed Screening") || note.nn.contains("Kids 4 A Quid") => // `.nn`: the pattern's groups bound here are mandatory
        Billing(film.nn, note.nn.split("&").map(_.plain).filter(_.nonEmpty).toList) // `.nn`: the pattern's groups bound here are mandatory
      case Presenter(film) => Billing(film.nn, Nil) // `.nn`: the bound group is mandatory
      case other           => Billing(other, Nil)
    }
  }

  def eventPage(html: String, card: Card): EventPage = {
    val page      = Jsoup.parse(html)
    val subtitle  = Option(page.selectFirst(".subtitle h2")).map(_.text.plain).getOrElse("")
    val facts     = Option(page.selectFirst(".subtitle h3"))
    val factsText = facts.map(_.text.plain).getOrElse("")
    val (year, runtime) = factsText match {
      case Header(year, rest) => (Option(year).map(_.toInt), rest.nn.hoursAndMinutes) // `.nn`: the bound group is mandatory
      case _                  => (None, None)
    }
    val credits = creditsOf(page)
    val detail: CinemaMovie => CinemaMovie = film => film.copy(
      movie      = film.movie.copy(runtimeMinutes = runtime, releaseYearUpperBound = year, genres = genresOf(page)),
      posterUrl  = Option(page.selectFirst(".et_pb_image_wrap img")).map(_.attr("src")).filter(_.nonEmpty),
      synopsis   = Some(page.select(".et_pb_post_content p").asScala.map(_.wholeText.plain).filter(text => text.nonEmpty && !text.toUpperCase(Locale.ROOT).startsWith("PLEASE NOTE")).mkString("\n\n")).filter(_.nonEmpty),
      cast       = ScraperParse.labelledItems(credits, "Starring:"),
      director   = ScraperParse.labelledItems(credits, "Director(s):"),
      trailerUrl = Option(page.selectFirst("a.trailer-link[media]")).map(_.attr("media")).flatMap(ScraperParse.canonicalTrailer),
      ageRating  = facts.flatMap(h3 => Option(h3.selectFirst("img[alt$=certificate]"))).map(_.attr("alt").stripSuffix(" certificate").plain).flatMap(AgeRating.normalize),
      filmUrl    = Some(card.url))
    val booking = TicketPage.findFirstIn(html)
    EventPage(billing(Option(page.selectFirst("h1")).map(_.text).getOrElse(card.title)), detail, booking,
      own = if booking.isEmpty then ownShowing(subtitle) else None)
  }

  /** The one day and time the page itself prints ("7th December 2026 | 7:00pm"). A run of days names no time. */
  private def ownShowing(subtitle: String): Option[LocalDateTime] =
    SingleDay.findFirstMatchIn(subtitle).flatMap(printed =>
      for
        parsed <- DayText.findFirstMatchIn(printed.group(1).nn) // `.nn`: the group is mandatory
        date   <- dayOf(parsed)
        time   <- ScrapeClock.meridiemClockAt(printed, 2, 4)
      yield date.atTime(time))

  private def dayOf(day: scala.util.matching.Regex.Match): Option[LocalDate] =
    for
      month    <- ScrapeDates.englishMonth(day.group(2).nn) // `.nn`: the group is mandatory
      dayMonth <- ScrapeDates.monthDay(day.group(1).nn.toInt, month) // `.nn`: the group is mandatory
    yield dayMonth.atYear(day.group(3).nn.toInt) // `.nn`: the group is mandatory

  /** The "Starring:", "Director(s):" ... facts, each a title element followed by its data. */
  private def creditsOf(page: org.jsoup.nodes.Document): Map[String, String] =
    page.select(".events-meta-title").asScala.flatMap(label =>
      Option(label.nextElementSibling).filter(_.hasClass("events-meta-data")).map(label.text.plain -> _.text.plain)).filter(_._2.nonEmpty).toMap

  private val NotGenres = Set("Movies", "Event Cinema", "Film Club", "Live Events", "K4AQ", "Relaxed Screening")

  private def genresOf(page: org.jsoup.nodes.Document): Seq[String] =
    page.select(".events-meta-data a[href*=/category/]").asScala.map(_.text.plain).filterNot(NotGenres.contains).toSeq
}
