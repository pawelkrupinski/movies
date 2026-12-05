package services.cinemas.uk

import java.time.{Instant, LocalDate, LocalDateTime}

import scala.util.Try

import models.*
import play.api.libs.json.*
import services.cinemas.common.{WixEventsClient, AgeRating, BookedScreening, ScrapeHorizon, ScraperParse, SlotsToMovies}
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of a UK cinema's Wix Events list (Empire Cinema Sandwich's home page, captured 2026-12-04): the
 * `<script id="wix-warmup-data">` block holds, under each events widget, an `events` array with one object for each screening:
 * `title` ("Ghosts: The Possession of Button House (12A)": the certificate ends it), `scheduling.config.startDate` (a UTC instant,
 * read in the venue's zone), `description` (the synopsis, then a "Runtime: 97 mins" line), `mainImage` and `slug` (the event's
 * page). The page also carries each screening's TicketSource link, "…/<film>/2026-12-04/19:45/t-…", which is its booking page.
 * It offers no cast, director, year, genre or country.
 */
object WixEventsCinemaParser {

  private final case class Slot(title: String, event: JsValue, dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening {
    def format: List[String] = Nil
  }

  private val Certified  = """\s*\((U|PG|12A?|15|18)\)\s*$""".r
  private val Runtime    = """(?im)^\s*Runtime:.*$""".r
  /** A TicketSource screening page, its slashes escaped as they are inside the page's JSON: day and time are what name the screening. */
  private val Booking    = """(https://www\.ticketsource\.com/[\w-]+/[\w-]+/(\d{4}-\d\d-\d\d)/(\d\d:\d\d)/t-\w+)""".r

  /** The page's screenings from `today` on, one film for each title. A page with no events data is a broken page, not an empty programme: it throws. */
  def films(html: String, origin: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val bookings = Booking.findAllMatchIn(html.replace("\\/", "/")).map(m => (m.group(2), m.group(3)) -> m.group(1)).toMap
    val slots = WixEventsClient.scheduledEvents(html).distinctBy(event => jsonText(event \ "id")).flatMap(slot(_, bookings))
    SlotsToMovies.fold(slots.filter(slot => ScrapeHorizon.includes(today)(slot.dateTime.toLocalDate)), _.title, _.showtime)((title, group, showtimes) => movie(title, group, origin, showtimes, cinema))
  }

  private def slot(event: JsValue, bookings: Map[(String, String), String]): Option[Slot] = {
    val config = event \ "scheduling" \ "config"
    for {
      raw   <- jsonText(event \ "title").map(_.plain)
      title  = Certified.replaceFirstIn(raw, "") if title.nonEmpty
      if !(config \ "scheduleTbd").asOpt[Boolean].contains(true)
      start <- (config \ "startDate").asOpt[String].flatMap(text => Try(Instant.parse(text)).toOption)
      when   = LocalDateTime.ofInstant(start, TimeZones.UnitedKingdom)
    } yield Slot(title, event, when, bookings.get((when.toLocalDate.toString, f"${when.getHour}%02d:${when.getMinute}%02d")))
  }

  private def movie(title: String, group: Seq[Slot], origin: String, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val event       = group.head.event
    val description = jsonText(event \ "description").getOrElse("")
    val raw         = jsonText(event \ "title").map(_.plain).getOrElse(title)
    CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = ScraperParse.minutesIn(description), rawTitle = Some(raw).filter(_ != title)),
      cinema    = cinema,
      posterUrl = jsonText(event \ "mainImage" \ "url"),
      filmUrl   = jsonText(event \ "slug").map(slug => s"$origin/event-details-1/$slug"),
      synopsis  = Some(Runtime.replaceAllIn(description, "").trim).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = Certified.findFirstMatchIn(raw).flatMap(m => AgeRating.normalize(m.group(1))))
  }
}
