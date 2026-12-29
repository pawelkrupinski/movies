package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeHorizon, ScraperParse}
import services.cinemas.uk.SchemaOrgWire.EventNode
import tools.JsonLdNodes
import tools.Whitespace.collapsedSpaces

/**
 * Pure reader of the Tivoli Theatre's own site (`tivoliwimborne.co.uk`, Wimborne), captured 2026-12-06:
 *
 *  - the "Film & Satellite" category page: a schema.org `Event` JSON-LD node for each upcoming event, with its name (the certificate in
 *    brackets, "I Play Rocky (12A)"; a provisional one "12A TBC"), page, poster, first screening (`startDate`, the venue's wall clock
 *    with an offset) and last day (`endDate`);
 *  - an event's page: the description's lines. A film types its screenings as free text, an evening line and a matinee line ("Monday
 *    11th, Tuesday 12th & Wednesday 13th January 7.30pm", "Matinee Tuesday 12th January 2.30pm"), the synopsis, "Starring A, B & C
 *    (117 mins)", a trailer's YouTube embed and a Book Now link; a satellite broadcast or a festival night types none (its screening
 *    is the event's `startDate`) and a recorded play names its "directed by".
 *
 * A typed day is its weekday and day of the month, placed on the one day of the event's first-to-last range that has both: the venue's
 * month is mistyped now and then (a matinee on "Wednesday 17th January" in an event running 15 to 17 February). A day no such day
 * has is dropped. The site states no year, genres or country.
 */
object TivoliWimborneParser {

  /** An event of the category page. */
  case class Event(name: String, page: String, poster: Option[String], first: LocalDateTime, lastDay: LocalDate)

  private val Bracketed = """(?i)\(\s*(U|PG|12A|12|15|18|R18)(\s+TBC)?\s*\)""".r
  private val Stated    = """(?i)\bcert(?:ificate)?\s+(U|PG|12A|12|15|18|R18)\b(\s+TBC\b)?""".r
  private val TypedDay  = """(?i)\b(Mon|Tues|Wednes|Thurs|Fri|Satur|Sun)day\s+(\d{1,2})""".r
  private val Runtime   = """\(\s*(\d+)\s*mins?\s*\)""".r
  private val Note      = ("""(?i)^(online ticket|adult:|child under|box office|bookings over|per transaction|please note|seating for|cert\b|certificate|early bird|""" +
    """tickets will|tickets for|groups of|red programme|blue programme|nt recorded screening|book now)""").r

  /** The events of the category page, in page order. */
  def events(category: String): Seq[Event] =
    JsonLdNodes.of(category).ofType("Event").map(_.as[EventNode]).flatMap(event)

  private def event(node: EventNode): Option[Event] =
    for
      name  <- node.name.map(raw => Jsoup.parse(raw).text.collapsedSpaces).filter(_.nonEmpty)
      page  <- node.url.filter(_.nonEmpty)
      first <- node.startDate.filter(_.length >= 19).flatMap(start => ScraperParse.isoDateTime(start.take(19)))
      last  <- node.endDate.flatMap(end => ScrapeClock.isoDate(end.take(10))).orElse(Some(first.toLocalDate))
    yield Event(name, page, node.image.filter(_.nonEmpty), first, last)

  /** The event as a film on the page: None when no screening is on sale within the horizon of `today`. */
  def film(event: Event, pageHtml: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val description = Option(Jsoup.parse(pageHtml, event.page).selectFirst("div.mec-single-event-description"))
    val lines       = description.toSeq.flatMap(_.children.asScala).flatMap(linesOf)
    val booking     = description.flatMap(d => Option(d.selectFirst("a[href]:containsOwn(Book Now)"))).map(_.attr("abs:href")).filter(_.nonEmpty)
    val typed       = lines.flatMap(typedScreenings(_, event))
    val starts      = if typed.nonEmpty then typed else Seq(event.first)
    val showtimes   = starts.distinct.sorted.filter(start => ScrapeHorizon.includes(today)(start.toLocalDate)).map(start => Showtime(dateTime = start, bookingUrl = booking))
    val (title, bracketed) = Bracketed.findFirstMatchIn(event.name) match {
      case Some(m) => (event.name.patch(m.start, "", m.end - m.start).collapsedSpaces, Some(m))
      case None    => (event.name, None)
    }
    val cast = lines.collectFirst { case line if line.startsWith("Starring") => ScraperParse.listItems(Runtime.replaceAllIn(line.stripPrefix("Starring"), "").trim) }.getOrElse(Nil)
    Option.when(showtimes.nonEmpty) {
      CinemaMovie(
        movie      = Movie(title = title, runtimeMinutes = lines.flatMap(Runtime.findFirstMatchIn(_)).headOption.map(_.group(1).nn.toInt).filter(_ > 0)), // `.nn`: the group is mandatory
        cinema     = cinema,
        posterUrl  = event.poster,
        filmUrl    = Some(event.page),
        synopsis   = Some(lines.filterNot(isNote(_, typed.nonEmpty, title)).mkString("\n")).filter(_.nonEmpty),
        cast       = cast,
        director   = lines.collectFirst { case line if line.toLowerCase(Locale.ROOT).startsWith("directed by ") => ScraperParse.listItems(line.drop("directed by ".length)) }.getOrElse(Nil),
        showtimes  = showtimes,
        trailerUrl = description.flatMap(d => d.select("iframe[data-src-cmplz]").asScala.map(_.attr("data-src-cmplz")).flatMap(ScraperParse.canonicalTrailer(_)).headOption),
        ageRating  = certificate(bracketed.orElse(Stated.findFirstMatchIn(lines.mkString("\n")))))
    }
  }

  /** A provisional certificate ("12A TBC") is none yet. */
  private def certificate(stated: Option[scala.util.matching.Regex.Match]): Option[String] =
    stated.filter(m => Option(m.group(2)).isEmpty).flatMap(m => AgeRating.normalize(m.group(1).nn)) // `.nn`: the group is mandatory

  /** The text lines of a description element: its text split at each `<br>`, an element's own lines. */
  private def linesOf(element: Element): Seq[String] =
    element.html.split("(?i)<br\\s*/?>").toSeq.map(line => Jsoup.parse(line).text.collapsedSpaces).filter(_.nonEmpty)

  /** The screenings a line types: each weekday and day it names, at the line's clock, placed in the event's days. */
  private def typedScreenings(line: String, event: Event): Seq[LocalDateTime] = {
    val days = TypedDay.findAllMatchIn(line).toSeq
    ScrapeClock.meridiemClockIn(line).filter(_ => days.nonEmpty).toSeq.flatMap { time =>
      days.flatMap(typed => event.first.toLocalDate.datesUntil(event.lastDay.plusDays(1)).iterator.asScala
        .find(day => day.getDayOfMonth == typed.group(2).nn.toInt && day.getDayOfWeek.name.toLowerCase(Locale.ROOT).startsWith(typed.group(1).nn.toLowerCase(Locale.ROOT).take(3))).map(_.atTime(time))) // `.nn`: the groups read here are mandatory
    }
  }

  private def isNote(line: String, typedScreenings: Boolean, title: String): Boolean =
    Note.findFirstIn(line).isDefined || line.startsWith("Starring") || line.toLowerCase(Locale.ROOT).startsWith("directed by ") ||
      line.equalsIgnoreCase(title) || (typedScreenings && TypedDay.findFirstIn(line).isDefined && ScrapeClock.meridiemClockIn(line).isDefined) ||
      Runtime.replaceAllIn(line, "").trim.isEmpty
}
