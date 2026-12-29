package services.cinemas.uk

import tools.LibraryEquality.given

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, FilmDetail, ScrapeDates, ScrapeHorizon, ScraperParse, ScrapeClock}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of Broadway Cinema & Theatre, Letchworth's own site (a Django site on Vista's booking, captured 2026-12-07). Its
 * `/cinema/whats-on/` page shows ONE day, printed without a year ("Wed 9 Dec"), as a teaser for each film (title, certificate badge,
 * poster, the first lines of the synopsis) with a button for each showing (its booking link and 24-hour time), and its date list names every
 * other day with a screening (`/cinema/whats-on/2026/12/10/`, a page a day with the same layout). A film's own page adds the
 * full synopsis, the certificate, the running time ("158 mins") and the trailer ([[detail]]).
 *
 * A title may carry the screening's kind ("Babies Screening: Focker In Law", "Subtitled Screening: Ebenezer"): the title is the film's
 * and the kind a format of the showings.
 */
object BroadwayLetchworthParser {

  private val DayLink = """^/cinema/whats-on/(20\d\d)/(\d\d)/(\d\d)/$""".r
  private val Kind    = """(?i)^((?:Babies|Subtitled|Relaxed|Autism[- ]Friendly|Dementia[- ]Friendly|Parent(?: and|\s*&)? Baby)\s+Screening)\s*:\s*(.+)$""".r

  /** The day a page shows: its heading's printed day ("Wed 9 Dec"), placed in the year its weekday falls in. */
  def shownDay(html: String, today: LocalDate): LocalDate =
    Jsoup.parse(html).select("h2").asScala.flatMap(h => UkPrintedDay.Pattern.findFirstMatchIn(h.text).flatMap(UkPrintedDay.date(_, today))).headOption
      .getOrElse(throw new IllegalArgumentException("the Broadway what's-on page prints no day: the site changed"))

  /** Every day of the page's date list: the days with a screening. */
  def calendar(html: String): Seq[LocalDate] =
    Jsoup.parse(html).select("a[href^=/cinema/whats-on/20]").asScala.toSeq.flatMap { link =>
      link.attr("href") match {
        case DayLink(year, month, day) => ScrapeDates.date(year.nn.toInt, month.nn.toInt, day.nn.toInt) // `.nn`: the pattern's groups bound here are mandatory
        case _                         => None
      }
    }.distinct.sorted

  /** The days to ask for beyond the page in hand: every calendar day from `today`, within the horizon. */
  def daysToAsk(calendar: Seq[LocalDate], inHand: LocalDate, today: LocalDate): Seq[LocalDate] =
    calendar.filter(day => day != inHand && !day.isBefore(today) && ScrapeHorizon.includes(today)(day))

  /** The path of a day's page. */
  private val DayPath = java.time.format.DateTimeFormatter.ofPattern("uuuu/MM/dd")
  def dayPath(day: LocalDate): String = s"/cinema/whats-on/${day.format(DayPath)}/"

  /** One day's teasers as films with that day's showings (none for a day before `today`). */
  def films(html: String, base: String, cinema: Cinema, day: LocalDate, today: LocalDate): Seq[CinemaMovie] = {
    require(shownDay(html, today) == day, s"the Broadway page asked for $day prints another day")
    val teasers = Jsoup.parse(html, base + "/").select("article.show-teaser").asScala.toSeq
    if day.isBefore(today) || !ScrapeHorizon.includes(today)(day) then Nil else teasers.flatMap(filmOf(_, cinema, day))
  }

  private def filmOf(teaser: Element, cinema: Cinema, day: LocalDate): Option[CinemaMovie] = {
    val link     = teaser.selectFirst(".show-teaser__title a")
    val (title, kind) = link.text.plain match {
      case Kind(kind, film) => (film.nn.plain, List(kind.nn.plain)) // `.nn`: the pattern's groups bound here are mandatory
      case printed          => (printed, Nil)
    }
    val showtimes = teaser.select(".show-teaser__sessions a[href*=/shows/book/]").asScala.toSeq.flatMap { session =>
      ScrapeClock.isoTime(session.text.plain).map(time => Showtime(LocalDateTime.of(day, time), Some(session.attr("abs:href")), None, kind))
    }
    Option.when(showtimes.nonEmpty)(CinemaMovie(
      movie     = Movie(title = title),
      cinema    = cinema,
      posterUrl = Option(teaser.selectFirst(".show-teaser__poster img")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl   = Some(link.attr("abs:href")).filter(_.nonEmpty),
      synopsis  = Option(teaser.selectFirst(".show-teaser__synopsis")).map(_.text.plain).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = Option(teaser.selectFirst(".show-teaser__title img[alt]")).map(_.attr("alt")).flatMap(AgeRating.normalize)))
  }

  /** A film's own page: the full synopsis, certificate, running time and trailer. */
  def detail(html: String): FilmDetail = {
    val page  = Jsoup.parse(html)
    val facts = page.select("table tr").asScala.flatMap(row => Option(row.selectFirst("th")).zip(Option(row.selectFirst("td"))).map((th, td) => th.text.plain -> td.text.plain)).toMap
    FilmDetail(
      synopsis       = Option(page.selectFirst("div.nested-intro")).map(_.text.plain).filter(_.nonEmpty),
      runtimeMinutes = facts.get("Runtime").flatMap(_.hoursAndMinutes),
      ageRating      = facts.get("Rating").flatMap(AgeRating.normalize),
      trailerUrl     = Option(page.selectFirst("iframe[src*=youtube]")).map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer))
  }
}
