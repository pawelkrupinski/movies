package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.ScrapeClock
import services.cinemas.common.{ListingFacts, ListingLedger, OnlyMovieEventsFilter, ScraperParse, ScrapedSlot, SingleSiteScraper, SlotsToMovies}
import tools.{HttpFetch, HttpRead, TimeValue}

/**
 * Generic client for any cinema running on the visualTicket platform by
 * visualnet.pl ("System Sprzedaży Biletów visualTicket"). The platform
 * serves all upcoming events for an institution on a single server-rendered
 * HTML page at `<baseUrl>/` (no JavaScript required). Each `div.event-item`
 * carries `data-date` (YYYY-MM-DD), `data-time` (HH:MM), and
 * `data-location-id` attributes; these are self-contained — the category
 * label and event title are children of the same div. The location id
 * identifies one physical venue when the institution hosts multiple
 * (e.g. Pałac Kultury Zagłębia operates both Kino Kadr and a theatre stage).
 *
 * Titles arrive with a ` - seans filmowy` suffix (or ` - seans filmowy dla
 * dzieci` for children's screenings) which is stripped before normalisation.
 *
 * Known venues:
 *   - Kino Studyjne Kadr (Dąbrowa Górnicza) — bilety.palac.art.pl, locationId=2
 *
 * One instance per venue; adding a new visualTicket-hosted cinema is a new
 * catalog line with the appropriate `baseUrl` and `locationId`.
 *
 * @param http       HTTP client (swap for [[clients.tools.FakeHttpFetch]] in tests).
 * @param baseUrl    Scheme + host of the venue's visualTicket portal, no trailing slash.
 * @param cinema     [[Cinema]] tag attached to every [[CinemaMovie]].
 * @param locationId Numeric location identifier for this venue within the portal.
 *                   Use [[VisualTicketClient.AnyLocation]] when the portal hosts
 *                   exactly one venue and no filtering is needed.
 */
class VisualTicketClient(
  http:       HttpFetch,
  baseUrl:    String,
  override val cinema: Cinema,
  locationId: VisualTicketLocationId = VisualTicketClient.AnyLocation
) extends SingleSiteScraper with OnlyMovieEventsFilter {

  protected def siteUrl: String = baseUrl

  protected def fetchUnfiltered()(using ListingLedger): Seq[CinemaMovie] =
    VisualTicketClient.parse(HttpRead.page(http, s"$baseUrl/"), cinema, locationId, baseUrl)
}

object VisualTicketClient {

  /** Sentinel value meaning "accept any location-id" — for single-venue portals. */
  val AnyLocation: VisualTicketLocationId = VisualTicketLocationId(-1)

  private val SeansFimowyRe = """(?i)\s*-\s*seans filmowy.*$""".r

  private[cinemas] def parse(html: String, cinema: Cinema, locationId: VisualTicketLocationId, baseUrl: String = ""): Seq[CinemaMovie] = {
    if (html.isEmpty) return Seq.empty

    val doc = Jsoup.parse(html, if (baseUrl.nonEmpty) baseUrl else "https://bilety.palac.art.pl")

    // Each screening is a self-contained `div.event-item` block whose
    // children carry all the information we need:
    //   div.event-group-label  — event category ("film", "film dla dzieci", …)
    //   data-date / data-time  — screening date and wall-clock start time
    //   data-location-id       — venue id within the institution
    //   h3.event-title > span  — raw event title
    //   a.btn-buy              — per-screening ticket booking link
    val slots = doc.select("div.event-item").asScala.toSeq.filter(isFilmAt(_, locationId)).flatMap(slotOf)

    SlotsToMovies.basic(slots, cinema)
  }

  private def isFilmAt(item: Element, locationId: VisualTicketLocationId): Boolean = {
    val loc = item.attr("data-location-id").toIntOption.fold(AnyLocation)(VisualTicketLocationId(_))
    (locationId == AnyLocation || loc == locationId) &&
      Option(item.selectFirst("div.event-group-label")).map(_.text.trim.toLowerCase(Locale.ROOT)).getOrElse("").contains("film")
  }

  private def slotOf(item: Element): Option[ScrapedSlot] =
    for {
      rawDate  <- Option(item.attr("data-date")).filter(_.nonEmpty)
      rawTime  <- Option(item.attr("data-time")).filter(_.nonEmpty)
      date     <- TimeValue.of(LocalDate.parse(rawDate))
      time     <- ScrapeClock.parseHHmm(rawTime)
      h3       <- Option(item.selectFirst("h3.event-title"))
      span     <- Option(h3.selectFirst("span[aria-hidden=true]"))
      rawTitle  = SeansFimowyRe.replaceFirstIn(span.text.trim, "").trim
      if rawTitle.nonEmpty
      bookingUrl = Option(item.selectFirst("a.btn-buy")).map(_.attr("abs:href")).filter(_.nonEmpty)
      poster     = Option(item.selectFirst("img.event-poster[src]")).map(_.attr("abs:src")).filter(_.nonEmpty)
      runtime    = ScraperParse.minutesIn(item.select("div.event-info").attr("aria-label"))
    } yield ScrapedSlot(rawTitle, LocalDateTime.of(date, time), bookingUrl, posterUrl = poster, facts = ListingFacts(runtime = runtime))
}
