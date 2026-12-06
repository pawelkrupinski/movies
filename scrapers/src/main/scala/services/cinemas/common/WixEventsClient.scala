package services.cinemas.common

import java.time.{Instant, LocalDate, LocalDateTime, ZoneId}
import java.time.temporal.ChronoUnit

import scala.util.Try

import models.*
import play.api.libs.json.*
import tools.{HttpFetch, HttpRead}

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
    SlotsToMovies.basic(slots, cinema)
  }

  /** An event's start: its `scheduling.config.startDate`, a UTC instant, read in the venue's zone and cut to the minute (a hall's editor
   *  can leave seconds in it, 19:00:22). None for an event with no date yet (`scheduleTbd`) or no readable start. */
  def startOf(event: JsValue, zone: ZoneId): Option[LocalDateTime] = {
    val config = event \ "scheduling" \ "config"
    for {
      start <- (config \ "startDate").asOpt[String].flatMap(s => Try(Instant.parse(s)).toOption)
      if !(config \ "scheduleTbd").asOpt[Boolean].contains(true)
    } yield LocalDateTime.ofInstant(start, zone).truncatedTo(ChronoUnit.MINUTES)
  }

  private def slot(event: JsValue, zone: ZoneId): Option[ScrapedSlot] =
    for {
      raw   <- (event \ "title").asOpt[String]
      title  = filmTitle(raw) if title.nonEmpty
      start <- startOf(event, zone)
    } yield ScrapedSlot(title, start)
}
