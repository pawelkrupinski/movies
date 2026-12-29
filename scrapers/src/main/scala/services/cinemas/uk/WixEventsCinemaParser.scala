package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import models.*
import services.cinemas.common.{WixEventsClient, WixEventsWire, AgeRating, BookedScreening, ScrapeHorizon, SlotsToMovies}
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of a UK cinema's Wix Events list (Empire Cinema Sandwich's home page, captured 2026-12-04): the
 * `<script id="wix-warmup-data">` block holds, under each events widget, an `events` array with one object for each screening:
 * `title` ("Ghosts: The Possession of Button House (12A)": the certificate ends it), `scheduling.config.startDate` (a UTC instant,
 * read in the venue's zone), `description` (the synopsis, then a "Runtime: 97 mins" line), `mainImage` and `slug` (the event's
 * page). The page also carries each screening's TicketSource link, "…/<film>/2026-12-04/19:45/t-…", which is its booking page.
 * It offers no cast, director, year, genre or country. A start may carry seconds a hall's editor left in (19:00:22): a screening starts on the minute.
 *
 * A small hall's list holds more than films, and its titles carry the day they were typed on ("The Seed of the Sacred Fig  Magic Lantern
 * Film Club Sunday December 13th  7pm", the New Vic, Tisbury, captured 2026-12-06): [[Programme.Mixed]] keeps the events that say they are
 * films (a certificate, a film club, a broadcast series, a "Runtime" line) and reads the title up to the day. A venue with no ticket
 * seller of its own sells on the event's page, which is then the booking link.
 */
object WixEventsCinemaParser {
  private val ClockKey = java.time.format.DateTimeFormatter.ofPattern("HH:mm")

  /** Where a venue's events are listed and what its list holds. */
  enum Programme(val listPath: String, val detailPath: String) derives CanEqual {
    /** Empire Sandwich: the home page lists film screenings only, each sold on TicketSource. */
    case Films extends Programme("", "event-details-1")
    /** The New Vic, Tisbury: the events page lists films among music nights, each sold on its own event page. */
    case Mixed extends Programme("/events", "events-1")
  }

  private final case class Slot(title: String, raw: String, event: WixEventsWire.Event, dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening {
    def format: List[String] = Nil
  }

  /** The day a hall typed into a title ("… Sunday December 13th 7pm", "– FRIDAY 22nd January 2027, 7.30PM"): from its weekday on. */
  private val TypedDay = """(?i)\s*[-–—]?\s*\b(?:mon|tues|wednes|thurs|fri|satur|sun)day\s+(?:\d{1,2}(?:st|nd|rd|th)?\b|(?:jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)[a-z]*\b).*$""".r
  private val FilmClub   = """(?i)\s*[-–—]?\s*Magic Lantern Film Club\s*$""".r
  /** What marks an event of a mixed list as a film: a broadcast series' prefix, or a film club's name. */
  private val FilmSeries = """(?i)^(?:NT ?Live|RBO|ROH|Met Opera)\b|\bFilm Club\b(?! Membership)""".r

  private val RuntimeWord = """(?i)\bruntime\b""".r
  private val Certified  = """\s*\((U|PG|12A?|15|18)\)\s*$""".r
  /** The description's running-time line: "Runtime: 97 mins", "Runtime 165 mins", "2 hours 20 mins. including one interval". */
  private val Runtime    = """(?im)^\s*(?:Runtime:?\s*)?\d+\s*(?:hours?|hrs?|mins?)\b.{0,40}$""".r
  /** A TicketSource screening page, its slashes escaped as they are inside the page's JSON: day and time are what name the screening. */
  private val Booking    = """(https://www\.ticketsource\.com/[\w-]+/[\w-]+/(\d{4}-\d\d-\d\d)/(\d\d:\d\d)/t-\w+)""".r

  /** The page's screenings from `today` on, one film for each title. A page with no events data is a broken page, not an empty programme: it throws. */
  def films(html: String, origin: String, cinema: Cinema, today: LocalDate, programme: Programme = Programme.Films): Seq[CinemaMovie] = {
    val bookings = Booking.findAllMatchIn(html.replace("\\/", "/")).map(m => (m.group(2).nn, m.group(3).nn) -> m.group(1).nn).toMap // `.nn`: the groups read here are mandatory
    val slots = WixEventsClient.scheduledEvents(html).distinctBy(_.idText).flatMap(slot(_, bookings, origin, programme))
    SlotsToMovies.fold(slots.filter(slot => ScrapeHorizon.includes(today)(slot.dateTime.toLocalDate)), _.title, _.showtime)((title, group, showtimes) => movie(title, group, origin, showtimes, cinema, programme))
  }

  private def eventPage(event: WixEventsWire.Event, origin: String, programme: Programme): Option[String] =
    event.slugText.map(slug => s"$origin/${programme.detailPath}/$slug")

  /** An event of a mixed list is a film when its title or description says so; every event of a films-only list is. */
  private def isFilm(raw: String, description: String, programme: Programme): Boolean = programme match {
    case Programme.Films => true
    case Programme.Mixed => Certified.findFirstIn(TypedDay.replaceFirstIn(raw, "")).isDefined || FilmSeries.findFirstIn(raw).isDefined || RuntimeWord.findFirstIn(description).isDefined
  }

  private def slot(event: WixEventsWire.Event, bookings: Map[(String, String), String], origin: String, programme: Programme): Option[Slot] = {
    for
      raw   <- event.titleText.map(_.plain)
      title  = Certified.replaceFirstIn(FilmClub.replaceFirstIn(TypedDay.replaceFirstIn(raw, ""), ""), "").trim if title.nonEmpty
      if isFilm(raw, event.descriptionText.getOrElse(""), programme)
      when  <- WixEventsClient.startOf(event, TimeZones.UnitedKingdom)
      booked = bookings.get((when.toLocalDate.toString, when.format(ClockKey)))
    yield Slot(title, raw, event, when, booked.orElse(eventPage(event, origin, programme).filter(_ => programme == Programme.Mixed)))
  }

  private def movie(title: String, group: SlotsToMovies.SlotGroup[Slot], origin: String, showtimes: Seq[Showtime], cinema: Cinema, programme: Programme): CinemaMovie = {
    val event       = group.first.event
    val description = event.descriptionText.getOrElse("")
    val raw         = group.first.raw
    CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = Runtime.findFirstIn(description).flatMap(_.hoursAndMinutes), rawTitle = Some(raw).filter(_ != title)),
      cinema    = cinema,
      posterUrl = event.imageText,
      filmUrl   = eventPage(event, origin, programme),
      synopsis  = Some(Runtime.replaceAllIn(description, "").trim).filter(_.nonEmpty),
      showtimes = showtimes,
      ageRating = Certified.findFirstMatchIn(TypedDay.replaceFirstIn(raw, "")).flatMap(m => AgeRating.normalize(m.group(1).nn))) // `.nn`: the group is mandatory
  }
}
