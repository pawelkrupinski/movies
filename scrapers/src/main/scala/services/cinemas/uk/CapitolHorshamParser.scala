package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.time.format.DateTimeFormatter

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeHorizon, ScraperParse, SlotsToMovies}
import tools.Whitespace.collapsedSpaces
import tools.TimeValue

/**
 * Pure reading of The Capitol Horsham's own site (`thecapitolhorsham.com`, a WordPress theatre and cinema, captured 2026-12-04):
 *
 *  - `/wp-json/wp/v2/events`: every event of the venue (71) with its page and its CSS classes. A screening is an event of
 *    `event_type-on-screen` (films, Met Opera, NT Live: 23); the others are stage shows and are no cinema listing;
 *  - an event's page: EVERY day it is on sale ("Saturday 05/12/2026"), each time with its booking link
 *    (`/book-tickets/?id=N`), the certificate (the title's rating icon), the synopsis, the trailer (a YouTube embed), the
 *    running time of the details list ("200 minutes") and, for an opera or a live broadcast, the "CAST" and "DIRECTOR" lines.
 *    It offers no year, country or genre. An event with no session on sale (a "Cinema Test Event") is no listing.
 */
object CapitolHorshamParser {

  private final case class Slot(dateTime: LocalDateTime, booking: Option[String], format: List[String]) extends BookedScreening

  private val DayFormat = DateTimeFormatter.ofPattern("dd/MM/yyyy")
  private val Trailer   = """https://www\.youtube\.com/embed/[\w-]+""".r
  private val Certified = """\s*\((U|PG|12A?|15|18)\)\s*$""".r

  /** The pages of the venue's screening events, in the order the API lists them. */
  def screeningLinks(events: String): Seq[String] = {
    val all = Json.parse(events).as[Seq[JsValue]]
    require(all.nonEmpty && all.size < 100, "the Capitol's events API answered nothing or a full page (per_page=100) — the site changed")
    all.filter(event => (event \ "class_list").asOpt[Seq[String]].exists(_.contains("event_type-on-screen"))).flatMap(event => (event \ "link").asOpt[String])
  }

  /** The event's showings and details off its page; none when nothing is on sale within the horizon of `today`. */
  def film(page: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val doc   = Jsoup.parse(page, url)
    val slots = for {
      row  <- doc.select("div#book-tickets div.row").asScala.toSeq
      day  <- row.select("p").asScala.headOption.flatMap(p => p.text.trim.split(' ').lastOption.flatMap(last => TimeValue.of(LocalDate.parse(last, DayFormat)))).toSeq if ScrapeHorizon.includes(today)(day)
      link <- row.select("a[href*=book-tickets]").asScala
      time <- ScrapeClock.meridiemClockIn(link.ownText).toSeq
    } yield Slot(day.atTime(time), Some(link.attr("abs:href")), Option(link.selectFirst("small")).map(_.text.trim).filter(_.nonEmpty).toList)
    val heading = Option(doc.selectFirst("h1")).map(_.ownText.collapsedSpaces).filter(_.nonEmpty)
    val title   = heading.map(Certified.replaceFirstIn(_, ""))
    // The certificate is the title's rating icon or, on an event without one, the "(12A)" its title ends with.
    val rating  = Option(doc.selectFirst("h1 img.bbfc-rating")).map(_.attr("alt").stripPrefix("Age rating ")).orElse(heading.flatMap(Certified.findFirstMatchIn(_).map(_.group(1)))).flatMap(AgeRating.normalize)
    title.filter(_ => slots.nonEmpty).flatMap(name => SlotsToMovies.fold(slots, _ => name, _.showtime)((_, _, showtimes) => movie(name, rating, doc, page, url, showtimes, cinema)).headOption)
  }

  private def movie(title: String, rating: Option[String], doc: Document, html: String, url: String, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val lines   = doc.select("article div.entry-content p").asScala.toSeq.flatMap(paragraph => paragraph.html.split("""<br\s*/?>""").toSeq.map(line => Jsoup.parse(line).text.collapsedSpaces)).filter(_.nonEmpty)
    val details = doc.select("div.event-details dl dt").asScala.flatMap(dt => Option(dt.nextElementSibling).map(dt.text.trim -> _.text.trim)).toMap
    CinemaMovie(
      movie      = Movie(title = title, runtimeMinutes = details.get("Duration").flatMap(ScraperParse.minutesIn)),
      cinema     = cinema,
      posterUrl  = Option(doc.selectFirst("meta[property=og:image]")).map(_.attr("content")).filter(_.nonEmpty),
      filmUrl    = Some(url),
      synopsis   = Some(synopsis(doc)).filter(_.nonEmpty),
      cast       = lines.find(_.startsWith("CAST ")).toSeq.flatMap(_.stripPrefix("CAST ").split(",").toSeq).map(_.trim).filter(_.nonEmpty),
      director   = lines.collectFirst { case DirectorLine(names) => names }.toSeq.flatMap(_.split(",").toSeq).map(_.trim).filter(_.nonEmpty),
      showtimes  = showtimes,
      trailerUrl = Trailer.findFirstIn(html),
      ageRating  = rating)
  }

  /** A relay's "DIRECTOR Ivo van Hove" line, or a Horsham Film Society screening's "Director: Kleber Mendonça Filho". */
  private val DirectorLine = """(?:DIRECTOR |Director:\s*)(.+)""".r

  /** What a description holds besides the film's own prose: the trailer prompt, a relay's cast block and runtime line, and a
   *  Horsham Film Society screening's credits and the society's notes after the prose (2026-12-05: "Director: …",
   *  "Language: …", "All films are shown in the original language…", "For more details on becoming a Member…"). */
  private val NotProse = Seq("Watch the official trailer", "CAST ", "ESTIMATED RUNTIME", "DIRECTOR ", "Director:", "Language:",
    "All films are shown in the original language", "For more details on becoming a Member")

  /** The event's description, its prose only. */
  private def synopsis(doc: Document): String =
    doc.select("article div.entry-content p").asScala.toSeq
      .filterNot(p => NotProse.exists(p.text.startsWith))
      .map(_.text.collapsedSpaces).filter(_.nonEmpty).mkString("\n\n")
}
