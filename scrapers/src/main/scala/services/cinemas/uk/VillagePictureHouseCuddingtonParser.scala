package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeHorizon, ScraperParse, SlotsToMovies}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of the Village Picture House's page on the Cuddington (Buckinghamshire) village site (a PHP site, captured 2026-12-07): an
 * article for each film, its poster and, in the article, paragraphs in a fixed order: the day and time ("Thursday 10th December  8.00 pm"),
 * then the film's year, certificate and running time ("2026  Cert. 12A  88 min."), the cast, the "Director:" line, the synopsis, the
 * critics' stars, a trailer frame and the doors line. A live broadcast has no year ("A National Theatre Live presentation Cert. 15 TBC 126
 * min.") and no cast or director line, so its first paragraph after the meta line is the synopsis. The days print no year, so each is placed
 * in the year its weekday falls in ([[UkPrintedDay]]); an article for a day long past drops out. A "Book Now" link opens the film's own
 * ticket page, which is the booking link.
 */
object VillagePictureHouseCuddingtonParser {

  private val Meta     = """(?i)^(?:(\d{4})\s+)?(?:.*?)Cert\.\s*([A-Za-z0-9]+)(?:\s*TBC)?\s+(\d+)\s*min""".r
  private val Director = """(?i)^Directors?:\s*(.+)$""".r

  private final case class Slot(title: String, dateTime: LocalDateTime, booking: Option[String], article: Element)

  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val articles = Jsoup.parse(html, base + "/").select("tr:has(div.articlebody)").asScala.toSeq
    require(articles.nonEmpty, s"$base/view-page has no film articles: the site changed")
    val slots = articles.flatMap(slotsOf(_, today))
    SlotsToMovies.fold(slots, _.title, slot => Showtime(slot.dateTime, slot.booking, None, Nil))((title, group, showtimes) => filmOf(title, group.first.article, cinema, showtimes))
  }

  /** The article's paragraphs as text, a line break kept as a new line. */
  private def paragraphs(article: Element): Seq[String] = {
    val body = article.selectFirst("div.articlebody").clone
    body.select("br").after("\\n")
    body.select("p").asScala.toSeq.map(_.wholeText.replace("\\n", "\n").split("\n").map(_.plain).filter(_.nonEmpty).mkString("\n")).filter(_.nonEmpty)
  }

  private def slotsOf(article: Element, today: LocalDate): Seq[Slot] = {
    val title   = article.selectFirst("h1").text.plain
    val booking = Option(article.selectFirst("a#bookings")).map(_.attr("abs:href")).filter(_.nonEmpty)
    paragraphs(article).headOption.toSeq.flatMap(_.split("\n").toSeq).flatMap(UkPrintedDay.spokenSlot(_, today))
      .filter(at => ScrapeHorizon.includes(today)(at.toLocalDate)).map(Slot(title, _, booking, article))
  }


  private def filmOf(title: String, article: Element, cinema: Cinema, showtimes: Seq[Showtime]): CinemaMovie = {
    val lines    = paragraphs(article).drop(1)
    val meta     = lines.headOption.flatMap(line => Meta.findFirstMatchIn(line.replace("\n", " ")))
    val rest     = lines.drop(1)
    val director = rest.zipWithIndex.collectFirst { case (Director(names), index) => (names.nn, index) } // `.nn`: the bound group is mandatory
    val synopsis = rest.drop(director.fold(0)(_._2 + 1)).takeWhile(!_.startsWith("★")).filterNot(isNote)
    CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = meta.map(_.group(3)).flatMap(minutes => s"$minutes min".hoursAndMinutes), releaseYear = meta.flatMap(m => Option(m.group(1))).map(_.toInt)),
      cinema    = cinema,
      posterUrl = Option(article.selectFirst("a.lightbox")).map(_.attr("abs:href")).filter(_.nonEmpty),
      synopsis  = Some(synopsis.mkString("\n\n")).filter(_.nonEmpty),
      cast      = director.flatMap((_, index) => Option.when(index > 0)(rest(index - 1))).toSeq.flatMap(ScraperParse.commaItems).map(_.replaceAll("""\s*\(voice\)$""", "")),
      director  = director.toSeq.flatMap((names, _) => ScraperParse.creditItems(names)),
      showtimes = showtimes,
      trailerUrl = Option(article.selectFirst("iframe[src*=youtube]")).map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer),
      ageRating = meta.map(_.group(2).nn).flatMap(AgeRating.normalize)) // `.nn`: the group is mandatory
  }

  /** The doors and content-advice lines after the synopsis. */
  private def isNote(line: String): Boolean = line.startsWith("Doors open") || line.startsWith("Contains")
}
