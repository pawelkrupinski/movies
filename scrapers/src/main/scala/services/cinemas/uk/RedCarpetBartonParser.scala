package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScraperParse}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of the Red Carpet Cinema & Cafe Bar's own site (Barton Marina, Staffordshire; ASP.NET, captured 2026-12-07). The Now Booking
 * page (`FilmSearch.aspx`) has a drop-down naming every film, event and notice by its id ([[filmIds]]); a film's page
 * (`FilmDetail.aspx?ID=3200`) is its title and certificate, a trailer, the synopsis, "Director:", "Cast:", "Film Length:", "Format:" and
 * "Cert:" lines and a "Screenings" table with a row for every day it plays, to the end of the booked weeks (a day printed as "Monday Dec 07",
 * no year, then "12:05PM", and a BOOK link into the seat plan). The page's other ids (opening hours, classes) have no running time and are not
 * films. A bracketed year closing a title ("Elf (2003)") is the film's production year; no poster is offered.
 */
object RedCarpetBartonParser {

  private val Paragraph     = """(?:<br\s*/?>\s*){2,}""".r
  private val Label         = """^([A-Za-z ]+):\s*(.*)$""".r

  /** The ids of the Now Booking page's drop-down (its "0" is the prompt), once each, in its order. */
  def filmIds(html: String): Seq[String] =
    Jsoup.parse(html).select("option[value]").asScala.toSeq.map(_.attr("value")).filter(id => id.matches("""\d+""") && id.toInt > 0).distinct

  /** One film page as the film it shows, none when it is no film (no running time) or has no screening left. */
  def film(html: String, pageUrl: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val page      = Jsoup.parse(html, pageUrl)
    val facts     = page.select("span.BlackText").asScala.flatMap(span => Label.findFirstMatchIn(span.text.plain).map(found => found.group(1).nn -> found.group(2).nn.plain)).toMap // `.nn`: the groups read here are mandatory
    val format    = facts.get("Format").filter(printed => printed.nonEmpty && printed != "2D").toList
    val showtimes = page.select("table[id$=grdDates_0] tr").asScala.toSeq.flatMap(showing(_, today, format))
      .filter(showing => ScrapeHorizon.includes(today)(showing.dateTime.toLocalDate)).distinct.sortBy(_.dateTime)
    for
      printed <- Option(page.selectFirst("span.FilmTitle")).map(_.text.plain).filter(_.nonEmpty)
      runtime <- facts.get("Film Length").flatMap(_.hoursAndMinutes) if showtimes.nonEmpty
    yield CinemaMovie(
      movie      = UkText.movieTitled(printed).copy(runtimeMinutes = Some(runtime)),
      cinema     = cinema,
      filmUrl    = Some(pageUrl),
      synopsis   = Option(page.selectFirst("span[id$=lblDescriptionShort_0]")).map(descriptionOf).filter(_.nonEmpty),
      cast       = ScraperParse.labelledItems(facts, "Cast"),
      director   = facts.get("Director").toSeq.flatMap(ScraperParse.creditItems),
      showtimes  = showtimes,
      trailerUrl = Option(page.selectFirst("div.video-container iframe[src*=youtube]")).map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer),
      ageRating  = facts.get("Cert").flatMap(AgeRating.normalize))
  }

  /** The description's paragraphs: the text between runs of two or more line breaks. */
  private def descriptionOf(span: Element): String =
    Paragraph.split(span.html).toSeq.map(part => Jsoup.parse(part).text.plain).filter(_.nonEmpty).mkString("\n\n")

  /** A screenings row "Monday Dec 07 | 12:05PM | BOOK": its day (month first), time and seat-plan link. */
  private def showing(row: Element, today: LocalDate, format: List[String]): Option[Showtime] = {
    val cells = row.select("td").asScala.toSeq.map(_.text.plain)
    for
      printed <- cells.lift(1)
      day     <- UkPrintedDay.MonthFirstPattern.findFirstMatchIn(printed)
      date    <- UkPrintedDay.monthFirstDate(day, today)
      time    <- cells.lift(2).flatMap(UkPrintedTime.first)
    yield Showtime(LocalDateTime.of(date, time), Option(row.selectFirst("a[href*=ViewSeats]")).map(_.attr("abs:href")).filter(_.nonEmpty), None, format)
  }
}
