package services.cinemas.common

import java.time.{Instant, LocalDateTime, ZoneId}
import java.time.temporal.ChronoUnit

import models.*
import play.api.libs.json.*
import tools.TimeValue

/** The hand-lookup readers of [[WixEventsClient]], frozen for the equivalence proof; delete with it once landed. */
object WixEventsClientFrozen {
  private val WarmupData = """(?s)<script[^>]*id="wix-warmup-data"[^>]*>(.*?)</script>""".r

  /** "KINO: ", "KINO-Extra: ", "Kino: " in front of the film's title. */
  private val EveningLabel = """(?i)^kino(?:-[\p{L}]+)?\s*:\s*""".r

  def filmTitle(title: String): String = EveningLabel.replaceFirstIn(title.trim, "").trim

  /** The page's `wix-warmup-data` JSON text. A page without the block is not a Wix page any more: it throws. */
  def warmupData(html: String): String =
    WarmupData.findFirstMatchIn(html).map(_.group(1)).getOrElse(throw new IllegalStateException("no wix-warmup-data block: not a Wix page any more"))

  /** Every scheduled event the page's Wix Events widgets list. A page with no events data is a broken page, not an empty programme: it throws. */
  def scheduledEvents(html: String): Seq[JsValue] = {
    val lists = (Json.parse(warmupData(html)) \\ "events").collect { case JsArray(items) => items.toSeq }.toSeq
    if (lists.isEmpty) throw new IllegalStateException("no Wix Events widget data on the page")
    lists.flatten.filter(e => (e \ "scheduling").isDefined)
  }

  /** The page's events at `postcode`, one row per title. */
  def parse(html: String, postcode: String, zone: ZoneId, cinema: Cinema): Seq[CinemaMovie] = {
    val slots = scheduledEvents(html).filter(e => (e \ "location" \ "fullAddress" \ "postalCode").asOpt[String].contains(postcode))
      .flatMap(slot(_, zone))
    SlotsToMovies.fold(slots, _.title, slot => Showtime(slot.start, bookingUrl = None))((title, group, showtimes) =>
      movie(title, group.flatMap(_.facts).headOption.getOrElse(WixFilmLine.Empty), group.flatMap(_.posterUrl).headOption, cinema, showtimes))
  }

  private def movie(title: String, facts: WixFilmLine, posterUrl: Option[String], cinema: Cinema, showtimes: Seq[Showtime]): CinemaMovie =
    CinemaMovie(
      movie     = Movie(title, runtimeMinutes = facts.runtimeMinutes, releaseYear = facts.year, genres = facts.genres, countries = facts.countries),
      cinema    = cinema,
      posterUrl = posterUrl,
      director  = facts.directors,
      showtimes = showtimes)

  /** One event, its facts read off the description's credit line and its poster off `mainImage`. */
  private final case class Slot(title: String, start: LocalDateTime, posterUrl: Option[String], facts: Option[WixFilmLine])

  /** An event's start: its `scheduling.config.startDate`, a UTC instant, read in the venue's zone and cut to the minute (a hall's editor
   *  can leave seconds in it, 19:00:22). None for an event with no date yet (`scheduleTbd`) or no readable start. */
  def startOf(event: JsValue, zone: ZoneId): Option[LocalDateTime] = {
    val config = event \ "scheduling" \ "config"
    for {
      start <- (config \ "startDate").asOpt[String].flatMap(s => TimeValue.of(Instant.parse(s)))
      if !(config \ "scheduleTbd").asOpt[Boolean].contains(true)
    } yield LocalDateTime.ofInstant(start, zone).truncatedTo(ChronoUnit.MINUTES)
  }

  private def slot(event: JsValue, zone: ZoneId): Option[Slot] =
    for {
      raw   <- (event \ "title").asOpt[String]
      title  = filmTitle(raw) if title.nonEmpty
      start <- startOf(event, zone)
    } yield Slot(title, start, ScraperParse.jsonText(event \ "mainImage" \ "url"),
      (event \ "description").asOpt[String].flatMap(WixFilmLine.parse))
}
