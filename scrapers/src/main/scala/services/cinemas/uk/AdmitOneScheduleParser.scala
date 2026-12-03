package services.cinemas.uk

import java.time.{DayOfWeek, LocalDate, Month}
import java.util.Locale

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, SlotsToMovies}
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
 * 14th January 2027"): a year-less heading is the first date from `today` on whose weekday it names.
 */
object AdmitOneScheduleParser {

  private val Heading = """(?i)(\p{L}+)\s+(\d{1,2})(?:st|nd|rd|th)\s+(\p{L}+)(?:\s+(\d{4}))?""".r

  private final case class Slot(title: String, card: Element, showtime: Showtime)

  /** The full schedule's films with their showtimes within the horizon of `today`. */
  def parse(html: String, url: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page = Jsoup.parse(html, url)
    require(page.selectFirst("div.films_on_day") != null, s"no '.films_on_day' on the Admit One page $url — the template changed")
    val slots = for {
      card  <- page.select("div[data-frame=full] div.filmCard").asScala.toSeq
      title <- Option(card.selectFirst("h2.overlay")).map(_.text.collapsedSpaces).filter(_.nonEmpty).toSeq
      row   <- card.select("tr:has(h5)").asScala.toSeq
      day   <- dayOf(row.selectFirst("h5").text, today).toSeq if ScrapeHorizon.includes(today)(day)
      link  <- row.select("a[href]").asScala.toSeq
      start <- ScrapeClock.atClock(day, link.text).toSeq
    } yield Slot(title, card, Showtime(dateTime = start, bookingUrl = Some(link.attr("abs:href")), format = formats(link)))
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => film(title, group.head.card, showtimes, cinema))
  }

  /** A row's day from its heading, or `None` for one that is no date (or whose weekday and day disagree). */
  def dayOf(heading: String, today: LocalDate): Option[LocalDate] =
    Heading.findFirstMatchIn(heading).flatMap { m =>
      val weekday = Try(DayOfWeek.valueOf(m.group(1).toUpperCase(Locale.ROOT))).toOption
      val month   = Try(Month.valueOf(m.group(3).toUpperCase(Locale.ROOT))).toOption
      for { w <- weekday; mo <- month; d <- Try(m.group(2).toInt).toOption
            day <- Option(m.group(4)).fold((today.getYear to today.getYear + 1).flatMap(year => date(year, mo, d)).find(!_.isBefore(today)))(year =>
              date(year.toInt, mo, d)) if day.getDayOfWeek == w } yield day
    }

  private def date(year: Int, month: Month, day: Int): Option[LocalDate] = Try(LocalDate.of(year, month, day)).toOption

  private def film(title: String, card: Element, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie =
    CinemaMovie(
      movie     = Movie(title = title),
      cinema    = cinema,
      posterUrl = Option(card.selectFirst(".img[data-src]")).map(_.attr("data-src")).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = Option(card.selectFirst("[data-cert]")).flatMap(cert => AgeRating.normalize(cert.attr("data-cert")))
    )

  /** A screening's tags, from the icons in its link's tooltip: only the formats we show (the venue also marks wheelchair
   *  access, licensed seating and £5 saver performances, which are not). */
  private def formats(link: Element): List[String] =
    link.select("img[title]").asScala.map(_.attr("title")).flatMap { title =>
      if (title.toLowerCase(Locale.ROOT).contains("subtitled")) Some("Subtitled")
      else if (title.toLowerCase(Locale.ROOT).contains("relaxed")) Some("Relaxed")
      else None
    }.toList.distinct
}
