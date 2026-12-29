package services.cinemas.common

import java.time.{Instant, LocalDate, LocalDateTime, ZoneId}
import java.time.temporal.ChronoUnit


import models.*
import play.api.libs.json.Json
import tools.{HttpFetch, HttpRead, TimeValue}

/**
 * A venue whose programme is a Wix Events list on its own Wix site — a small house
 * that screens a film an evening a week and sells the tickets itself, so no
 * aggregator lists it (Steinhaus, Bautzen).
 *
 * Wix server-renders the events widget's data into the page, in the
 * `<script type="application/json" id="wix-warmup-data">` block: under
 * `appsWarmupData.<app>.<widget>.events.events`, one object per event with its
 * `title`, its `location` (name, `fullAddress.postalCode`) and
 * `scheduling.config.startDate` — a UTC instant, read in the venue's zone.
 *
 * One list can hold more than the venue's own evenings: Steinhaus lists a partner
 * club's "Herbstkino" in Bischofswerda beside its own. An event counts only when
 * its location's postcode is the venue's.
 *
 * A house labels its film evenings ("KINO: Vaterland", "KINO-Extra: Vier Minus
 * Drei"); that label goes, so the title is the film's ([[filmTitle]]).
 */
class WixEventsClient(
  http: HttpFetch,
  page: String,
  postcode: String,
  /** The venue's zone, the one its evenings' instants are read in. */
  zone: ZoneId,
  override val cinema: Cinema,
  /** The day the listing is read from, asked per scrape: today at the venue. */
  today: => LocalDate
) extends SingleSiteScraper {
  protected def siteUrl: String = page

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val from = today
    ScrapeHorizon.startingOn(from)(WixEventsClient.parse(HttpRead.page(http, page), postcode, zone, cinema))
  }
}

object WixEventsClient {
  private val WarmupData = """(?s)<script[^>]*id="wix-warmup-data"[^>]*>(.*?)</script>""".r

  /** "KINO: ", "KINO-Extra: ", "Kino: " in front of the film's title. */
  private val EveningLabel = """(?i)^kino(?:-[\p{L}]+)?\s*:\s*""".r

  def filmTitle(title: String): String = EveningLabel.replaceFirstIn(title.trim, "").trim

  /** The page's `wix-warmup-data` JSON text. A page without the block is not a Wix page any more: it throws. */
  def warmupData(html: String): String =
    WarmupData.findFirstMatchIn(html).map(_.group(1).nn).getOrElse(throw new IllegalStateException("no wix-warmup-data block: not a Wix page any more")) // `.nn`: the group is mandatory

  /** Every scheduled event the page's Wix Events widgets list. A page with no events data is a broken page, not an empty programme: it throws. */
  def scheduledEvents(html: String): Seq[WixEventsWire.Event] = {
    val lists = Json.parse(warmupData(html)).as[Seq[Seq[WixEventsWire.Event]]](using WixEventsWire.eventLists)
    if lists.isEmpty then throw new IllegalStateException("no Wix Events widget data on the page")
    lists.flatten.filter(_.scheduled)
  }

  /** The event an event page's warmup data holds. A page without it is a broken page: it throws. */
  def pageEvent(html: String): WixEventsWire.Event =
    Json.parse(warmupData(html)).as[Seq[WixEventsWire.Event]](using WixEventsWire.singleEvents).find(_.scheduled)
      .getOrElse(throw new IllegalStateException("no Wix event on the page: the site changed"))

  /** The page's events at `postcode`, one row per title. */
  def parse(html: String, postcode: String, zone: ZoneId, cinema: Cinema): Seq[CinemaMovie] = {
    val slots = scheduledEvents(html).filter(_.postalCode.contains(postcode))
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
  def startOf(event: WixEventsWire.Event, zone: ZoneId): Option[LocalDateTime] =
    for
      start <- event.startDate.flatMap(s => TimeValue.of(Instant.parse(s)))
      if !event.scheduleTbd
    yield LocalDateTime.ofInstant(start, zone).truncatedTo(ChronoUnit.MINUTES)

  private def slot(event: WixEventsWire.Event, zone: ZoneId): Option[Slot] =
    for
      raw   <- event.title
      title  = filmTitle(raw) if title.nonEmpty
      start <- startOf(event, zone)
    yield Slot(title, start, event.imageText,
      event.description.flatMap(WixFilmLine.parse))
}
