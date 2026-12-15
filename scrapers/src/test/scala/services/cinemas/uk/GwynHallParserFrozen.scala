package services.cinemas.uk

import java.time.{Duration, LocalDate, LocalDateTime, LocalTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.{JsNull, JsObject, JsValue, Json}
import services.cinemas.common.{AgeRating, FilmDetail, ScrapeHorizon, ScraperParse, SlotsToMovies}
import tools.Whitespace.collapsedSpaces
import tools.TimeValue

/**
 * Pure parser for Gwyn Hall, Neath (`gwynhall.com`: WordPress with the Bigwave events plugin, ticketed by Tapos at
 * `booking.gwynhall.com`), captured 2026-12-05:
 *
 *  - the plugin's REST list `wp-json/bigwave-events/v1/events?what=cinema,event-cinema&date_from=<today>&limit=-1`: an event a
 *    film (its title, whole synopsis, poster, running slot `start_time`..`end_time`, the page `permalink`), whose
 *    `recurring_instances` are every screening it has (day, time, room, a booking link where the screening is on sale), the
 *    first of them again as the event's own date. A single-screening event has no instances and sells through `booking_url`.
 *    A subtitled showing is an event of its own, titled "… (SUBTITLED)";
 *  - the event page (`/events/<slug>/`): age rating, cast and director in a post-meta list, and the YouTube trailer.
 *
 * The event's slot is the film's running time as the venue sets it (Hexed 11:00-12:43, 103 minutes). The list states no year,
 * country, genre or original title.
 */
object GwynHallParserFrozen {

  private val Subtitled = """(?i)\s*\(subtitled\)\s*$""".r
  private val RoomPrefix = "Gwyn Hall - "

  /** The films with their screenings on or after `today`, a subtitled showing folded into its film. */
  def films(json: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val events = (Json.parse(json) \ "events").asOpt[Seq[JsObject]].getOrElse(throw new IllegalStateException("no 'events' in the Gwyn Hall list — the plugin changed"))
    SlotsToMovies.mergeMovies(events.flatMap(film(_, cinema, today)), _.movie.title, SlotsToMovies.byTimeAndRoom)
  }

  private def film(event: JsObject, cinema: Cinema, today: LocalDate): Option[CinemaMovie] =
    for {
      raw      <- text(event, "title")
      permalink = text(event, "permalink")
      subtitled = Subtitled.findFirstIn(raw).isDefined
      title     = Subtitled.replaceFirstIn(raw, "").collapsedSpaces
      showtimes = screenings(event, permalink, subtitled, today) if showtimes.nonEmpty
    } yield CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = runtime((event \ "date").getOrElse(JsNull))),
      cinema    = cinema,
      posterUrl = text(event, "featured_image"),
      filmUrl   = permalink,
      synopsis  = text(event, "content").map(Jsoup.parse(_).text.collapsedSpaces).filter(_.nonEmpty),
      showtimes = showtimes)

  /** The event's own date and every recurring instance, once each, the cancelled and the past dropped. A screening with no
   *  booking link of its own is booked from the event's page, which lists it. */
  private def screenings(event: JsObject, permalink: Option[String], subtitled: Boolean, today: LocalDate): Seq[Showtime] = {
    val own       = Seq(event -> (event \ "date").as[JsObject])
    val instances = (event \ "recurring_instances").asOpt[Seq[JsObject]].getOrElse(Nil).map(instance => instance -> instance)
    (own ++ instances).flatMap { case (source, when) => showtime(source, when, permalink, subtitled, today) }
  }

  private def showtime(source: JsObject, when: JsObject, permalink: Option[String], subtitled: Boolean, today: LocalDate): Option[Showtime] =
    for {
      day   <- text(when, "event_date").orElse(text(when, "date")).flatMap(date => TimeValue.of(LocalDate.parse(date))) if ScrapeHorizon.includes(today)(day)
      start <- text(when, "start_time").flatMap(clock)
      if !(source \ "cancelled").asOpt[Boolean].contains(true)
    } yield Showtime(
      dateTime   = LocalDateTime.of(day, start),
      bookingUrl = text(source, "booking_url").orElse(permalink),
      room       = (source \ "location" \ "title").asOpt[String].map(_.stripPrefix(RoomPrefix).trim).filter(_.nonEmpty),
      format     = if (subtitled) List("Subtitled") else Nil)

  /** The slot between the event's start and end, as the venue's running time. */
  private def runtime(date: JsValue): Option[Int] =
    for {
      start <- (date \ "start_time").asOpt[String].flatMap(clock)
      end   <- (date \ "end_time").asOpt[String].flatMap(clock)
      minutes = Duration.between(start, end).toMinutes.toInt if minutes > 0
    } yield minutes

  private def clock(value: String): Option[LocalTime] = TimeValue.of(LocalTime.parse(value))

  private def text(node: JsValue, field: String): Option[String] = (node \ field).asOpt[String].map(_.trim).filter(_.nonEmpty)

  /** An event's page: the post-meta list's age rating, cast and director ("A|B") and the trailer. */
  def detail(html: String): FilmDetail = {
    val page  = Jsoup.parse(html)
    val facts = page.select("ul.vcex-post-meta li").asScala.flatMap { item =>
      Option(item.selectFirst("span.meta-label")).map(label => label.text.trim.stripSuffix(":") -> item.text.stripPrefix(label.text).trim)
    }.toMap
    def names(label: String): Seq[String] = facts.get(label).toSeq.flatMap(ScraperParse.creditItems)
    FilmDetail(
      cast       = names("Cast"),
      director   = names("Director"),
      ageRating  = facts.get("Age Rating").flatMap(AgeRating.normalize),
      trailerUrl = Option(page.selectFirst("div.vcex-video iframe[src*=youtube.com/embed]")).map(_.attr("src").trim).filter(_.nonEmpty))
  }
}
