package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime, LocalTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, FilmDetail, ScrapeHorizon, ScraperParse}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}
import tools.TimeValue

/**
 * Pure reading of the Phoenix Cinema's pages on the Pickaquoy Centre's site (Kirkwall, Orkney; an Umbraco site, captured 2026-12-07). The
 * cinema's "What's on" page is a block for each film and event with its title, its poster (a background image), the certificate (a class,
 * `c-pg`, `c-12a`) and its days as free text: "Friday 11 December: 1500 & 1900  Saturday 12 December: 1130  Sunday 13 December: 1715
 * (Subtitled)", a four-digit 24-hour time and an optional note in brackets ("3D", "Subtitled", "Relaxed"), the note a format of that
 * showing. The days print no year, so each is placed in the year its weekday falls in ([[UkPrintedDay]]). Every block links the booking
 * site, which is the showings' booking link, and "More info & times", the film's own page, which adds the running time, the trailer
 * and the synopsis ([[detail]]).
 */
object PickaquoyKirkwallParser {

  private val Time        = """(\d{4})(?:\s*\(([^)]+)\))?""".r
  private val Poster      = """url\('([^']+)'\)""".r
  private val Certificate = """\bc-([a-z0-9]+)\b""".r

  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val blocks = Jsoup.parse(html, base + "/").select("div.cinema-list-item").asScala.toSeq
    require(blocks.nonEmpty, s"$base/cinema/whats-on has no film blocks: the site changed")
    blocks.flatMap(filmOf(_, base, cinema, today))
  }

  private def filmOf(block: Element, base: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val booking   = Option(block.selectFirst("div.booknow-button a")).map(_.attr("abs:href")).filter(_.nonEmpty)
    val showtimes = showingsOf(block, today, booking)
    Option.when(showtimes.nonEmpty)(CinemaMovie(
      movie     = UkText.movieTitled(block.selectFirst("h2").text.plain),
      cinema    = cinema,
      posterUrl = Option(block.selectFirst("div.movie-thumb")).flatMap(thumb => Poster.findFirstMatchIn(thumb.attr("style"))).map(found => s"$base${found.group(1)}"),
      filmUrl   = Option(block.selectFirst("div.booknow-button-info a")).map(_.attr("abs:href")).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = certificateOf(block)))
  }

  /** The certificate a listing block or a film page states as its `div.certificate`'s class ("c-12a"). */
  private def certificateOf(element: Element): Option[String] =
    Option(element.selectFirst("div.certificate")).flatMap(cert => Certificate.findFirstMatchIn(cert.className)).map(_.group(1).nn).flatMap(AgeRating.normalize) // `.nn`: the group is mandatory

  private def showingsOf(block: Element, today: LocalDate, booking: Option[String]): Seq[Showtime] = {
    val text = Option(block.selectFirst("div.movie-times")).map(_.text.plain).getOrElse("")
    daysOf(text, today).flatMap { case (day, times) => timesOf(times).map { case (time, note) => Showtime(LocalDateTime.of(day, time), booking, None, note.toList) } }
      .filter(showing => ScrapeHorizon.includes(today)(showing.dateTime.toLocalDate)).distinct.sortBy(_.dateTime)
  }

  /** The printed days of a line with the text after each: "Friday 11 December: 1500 & 1900 Saturday 12 December: 1130". */
  private def daysOf(text: String, today: LocalDate): Seq[(LocalDate, String)] = {
    val days = UkPrintedDay.Pattern.findAllMatchIn(text).toSeq
    days.zip(days.drop(1).map(_.start) :+ text.length).flatMap { case (day, end) =>
      UkPrintedDay.date(day, today).map(_ -> text.substring(day.end, end))
    }
  }

  private def timesOf(text: String): Seq[(LocalTime, Option[String])] =
    Time.findAllMatchIn(text).toSeq.flatMap { printed =>
      TimeValue.of(LocalTime.of(printed.group(1).nn.take(2).toInt, printed.group(1).nn.drop(2).toInt)).map(_ -> Option(printed.group(2)).map(_.plain)) // `.nn`: the groups read here are mandatory
    }

  /** A film's own page: the running time, trailer and synopsis. */
  def detail(html: String): FilmDetail = {
    val page = Jsoup.parse(html)
    FilmDetail(
      synopsis       = Some(page.select("div.cinema-list-desc p").asScala.map(_.text.plain).filter(_.nonEmpty).mkString("\n\n")).filter(_.nonEmpty),
      runtimeMinutes = Option(page.selectFirst("span.run-time-duration")).flatMap(_.text.hoursAndMinutes),
      trailerUrl     = Option(page.selectFirst("div.cinema-list-trailer iframe[src*=youtube]")).map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer),
      ageRating      = certificateOf(page))
  }
}
