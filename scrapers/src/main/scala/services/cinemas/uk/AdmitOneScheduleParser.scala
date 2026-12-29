package services.cinemas.uk

import tools.LibraryEquality.given

import java.time.{DayOfWeek, LocalDate, Month, Period}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeDates, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for the Admit One venue sites that print a "full schedule" (Merlin Cinemas' `<town>.merlincinemas.co.uk`):
 * `div[data-frame=full]` holds a `div.filmCard.full` per film, with a table row per day it plays and a booking link per
 * time. (The page's per-day frames repeat the first fortnight of the same screenings: the full frame is read alone.)
 *
 * {{{
 * <div class="filmCard full" data-film="112291-hexed">
 *   <div class="img" data-src="https://www.merlincinemas.co.uk/media/film_images/112291/….jpg"><h2 class="overlay">Hexed</h2>
 *     <div data-cert="PG" class="cert"></div></div>
 *   <table><tr><td><h5>Thursday 3rd December</h5>
 *     <a href="https://merlinprestatyn.admit-one.eu/?p=tickets&perfCode=33381"><div class="tooltip"><img title="Subtitled">…</div>16:45</a>
 * }}}
 *
 * A day heading names no year for the next twelve months ("Thursday 3rd December") and ends in it beyond ("Thursday
 * 14th January 2027"): a year-less heading is the first date from `today` on whose weekday it names. The ordinal
 * suffix and the full names are optional ("Sat 05 Dec": [[AdmitOnePanelsParser]]'s day tabs of Parkway Barnsley).
 */
object AdmitOneScheduleParser {

  private val Heading    = """(?i)(\p{L}+)\s+(\d{1,2})(?:st|nd|rd|th)?\s+(\p{L}+)(?:\s+(\d{4}))?""".r
  /** "Saturday December 5th": a Jacro site that prints the month before the day (the Stag Sevenoaks). */
  private val MonthFirst = """(?i)(\p{L}+)\s+(\p{L}+)\s+(\d{1,2})(?:st|nd|rd|th)?(?:\s+(\d{4}))?""".r

  /** The full schedule's films with their showtimes within the horizon of `today`. */
  def parse(html: String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page = Jsoup.parse(html, url)
    require(Option(page.selectFirst("div.films_on_day")).isDefined, s"no '.films_on_day' on the Admit One page $url — the template changed")
    val slots = for
      card  <- page.select("div[data-frame=full] div.filmCard").asScala.toSeq
      title <- Option(card.selectFirst("h2.overlay")).map(_.text.collapsedSpaces).filter(_.nonEmpty).toSeq
      row   <- card.select("tr:has(h5)").asScala.toSeq
      day   <- dayOf(row.selectFirst("h5").text, today).toSeq if ScrapeHorizon.includes(today)(day)
      link  <- row.select("a[href]").asScala.toSeq
      start <- ScrapeClock.atClock(day, link.text).toSeq
    yield AdmitOneSlot(title, card, Showtime(dateTime = start, bookingUrl = Some(link.attr("abs:href")), format = formats(link)))
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => film(title, group.first.card, showtimes, cinema))
  }

  /** A row printing its day ("Fri 04 Dec") and its time ("14:35") beside its booking `link`, as a screening within the horizon of `today`. */
  def printedShowtime(label: String, time: String, link: Element, today: LocalDate): Option[Showtime] =
    for
      day   <- dayOf(label, today) if ScrapeHorizon.includes(today)(day)
      start <- ScrapeClock.atClock(day, time)
    yield Showtime(dateTime = start, bookingUrl = Some(link.attr("abs:href")))

  /** A row's day from its heading, or `None` for one that is no date (or whose weekday and day disagree). */
  def dayOf(heading: String, today: LocalDate): Option[LocalDate] =
    words(heading).flatMap { (weekdayWord, dayDigits, monthWord, yearDigits) =>
      for
        weekday <- DayOfWeek.values.find(named(_, weekdayWord))
        month   <- Month.values.find(named(_, monthWord))
        day     <- dayDigits.toIntOption
        date    <- yearDigits.fold(ScrapeDates.monthDay(day, month.getValue).flatMap(ScrapeDates.upcomingDate(_, today, Period.ZERO)))(year =>
                     ScrapeDates.date(year.toInt, month.getValue, day)) if date.getDayOfWeek == weekday
      yield date
    }

  /** A heading's weekday, day, month and year words, whichever of the day and the month it prints first. */
  private def words(heading: String): Option[(String, String, String, Option[String])] =
    Heading.findFirstMatchIn(heading).map(m => (m.group(1).nn, m.group(2).nn, m.group(3).nn, Option(m.group(4)))) // `.nn`: the groups read here are mandatory
      .orElse(MonthFirst.findFirstMatchIn(heading).map(m => (m.group(1).nn, m.group(3).nn, m.group(2).nn, Option(m.group(4))))) // `.nn`: the groups read here are mandatory

  /** Whether `word` is the constant's English name, or its first three letters or more ("Sat", "Dec"). */
  private def named(constant: Enum[?], word: String): Boolean =
    word.length >= 3 && constant.name.startsWith(word.toUpperCase(Locale.ROOT))

  private def film(title: String, card: Element, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie =
    CinemaMovie(
      movie     = Movie(title = title),
      cinema    = cinema,
      posterUrl = Option(card.selectFirst(".img[data-src]")).map(_.attr("data-src")).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = Option(card.selectFirst("[data-cert]")).flatMap(cert => AgeRating.normalize(cert.attr("data-cert")))
    )

  /** A screening's tags, from the icons in its link's tooltip: only "Subtitled" is a format `ScreeningTokens` keeps (the
   *  venue also marks wheelchair access, licensed seating, £5 saver and relaxed performances, which are not). */
  private def formats(link: Element): List[String] =
    if link.select("img[title]").asScala.exists(_.attr("title").toLowerCase(Locale.ROOT).contains("subtitled")) then List("Subtitled") else Nil
}
