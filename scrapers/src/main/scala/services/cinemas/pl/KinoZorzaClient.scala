package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeDates, ScraperParse, ScrapeRuntime}
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.{SingleSiteScraper, PageDetails, FilmDetail}
import tools.{HttpFetch, HttpRead}

/**
 * Kino Zorza (Rzeszów) — run by Regionalna Fundacja Filmowa. The cinema
 * publishes a server-rendered weekly repertoire at `/repertuar`, listing ALL
 * days on a single page (no per-day pagination).
 *
 * Each date block is a pair of sibling elements:
 *   - `div.fullrepertoire-date > h3` — date in `DD.MM` format (no year).
 *   - `div.fullrepertoire-content` — the films for that day.
 *
 * Within a content block each film occupies a wrapper `<div>` containing:
 *   - `div.repertoire-title a.on-repertoire[title]` — the film title and
 *     the cinema-relative film URL (`/film/<slug>`).
 *   - `div.repertoire-hall:not(.repertoire-mobile)` — a three-column hall
 *     grid (Sala widowiskowa / Sala czerwona / Sala niebieska). Each column
 *     child `<div>` holds zero or more `span.timeItem` elements (`HH:MM`).
 *
 * Booking is via the cinema's generic MSI portal (`https://bilety.kinozorza.pl/MSI`);
 * there are no per-screening URLs on the repertoire page, so `bookingUrl` is
 * always `None`.
 *
 * The year is inferred: if the page's `DD.MM` date falls before `today`, the
 * date belongs to next year — this handles the January page-turn correctly.
 *
 * Each film's `/film/<slug>` page states its facts as `<strong>label:</strong>
 * value<br>` pairs under `div#movie-details` — "reżyseria", "produkcja",
 * "czas trwania" ("1h 50m"), "premiera" ("30 września 2026", the year read) —
 * read as the deferred detail ([[fetchFilmDetail]]). Without the director,
 * "KLAPS! - Rozważna i romantyczna" read as Ang Lee's 1995 film; its page
 * credits Georgia Oakley, the 2026 one.
 */
class KinoZorzaClient(
  protected val http:             HttpFetch,
  override val cinema: Cinema = KinoZorza,
  today:            => LocalDate
) extends SingleSiteScraper with PageDetails {

  import KinoZorzaClient.*

  override val detailGroup: String = "kino-zorza"

  protected def detailParser: String => FilmDetail = parseDetail

  protected def siteUrl: String = BaseUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val html = HttpRead.page(http, RepertoireUrl)
    val document  = Jsoup.parse(html)
    val slots = parseDocument(document, today)

    SlotsToMovies.fold(slots, _.filmUrl, s => Showtime(s.dateTime, bookingUrl = None, room = Some(s.hall)),
      distinctBy = SlotsToMovies.byTimeAndRoom) { (_, group, showtimes) =>
      val head = group.first
      CinemaMovie(
        movie     = Movie(head.title),
        cinema    = cinema,
        filmUrl   = Some(BaseUrl + head.filmUrl),
        showtimes = showtimes
      )
    }
  }
}

object KinoZorzaClient {

  val BaseUrl        = "https://www.kinozorza.pl"
  val RepertoireUrl  = s"$BaseUrl/repertuar"

  /** The three hall columns, in document order. */
  private val Halls = IndexedSeq("Sala widowiskowa", "Sala czerwona", "Sala niebieska")

  /** The film page's `<strong>label:</strong> value` facts under `div#movie-details`. */
  private[cinemas] def parseDetail(html: String): FilmDetail = {
    val details = Option(Jsoup.parse(html, BaseUrl).selectFirst("div#movie-details"))
    val fields  = details.map(ScraperParse.strongLabeledFields).getOrElse(Map.empty)
    def names(label: String) = fields.get(label).toSeq.flatMap(ScraperParse.commaItems)
    FilmDetail(
      synopsis       = details.flatMap(d => Option(d.selectFirst("p"))).map(_.text.trim).filter(_.length > 40),
      genres         = ScraperParse.genreNames(names("gatunek")),
      trailerUrl     = details.flatMap(d => Option(d.selectFirst("iframe[src*=youtube]"))).map(_.attr("src"))
                         .flatMap(ScraperParse.canonicalTrailer),
      director       = names("reżyseria"),
      countries      = names("produkcja"),
      runtimeMinutes = fields.get("czas trwania").flatMap(ScrapeRuntime.hoursMinutesRuntime),
      releaseYear    = fields.get("premiera").flatMap(ScraperParse.yearIn))
  }

  private[cinemas] case class RawSlot(title: String, filmUrl: String, dateTime: LocalDateTime, hall: String)

  private[cinemas] def parseDocument(document: Document, today: LocalDate): Seq[RawSlot] = {
    // The date blocks and content blocks are adjacent siblings inside the same
    // container. We walk them in pairs: fullrepertoire-date → fullrepertoire-content.
    val dateDivs    = document.select("div.fullrepertoire-date").asScala.toSeq
    val contentDivs = document.select("div.fullrepertoire-content").asScala.toSeq

    dateDivs.zip(contentDivs).flatMap { case (dateDiv, contentDiv) =>
      parseDate(dateDiv, today) match {
        case None       => Seq.empty
        case Some(date) => parseContent(contentDiv, date)
      }
    }
  }

  /** Extract a `LocalDate` from `<h3>DD.MM …</h3>`, guessing the year from
    * `today`. A date that would be more than 60 days in the past relative to
    * today is assumed to belong to next year (handles the December→January turn). */
  private def parseDate(dateDiv: Element, today: LocalDate): Option[LocalDate] = {
    val h3 = Option(dateDiv.selectFirst("h3")).map(_.text.trim).getOrElse("")
    ScrapeDates.parseNumericDayMonth(h3).flatMap(ScrapeDates.upcomingDate(_, today))
  }

  /** Parse all film rows in one day's `div.fullrepertoire-content`. */
  private def parseContent(contentDiv: Element, date: LocalDate): Seq[RawSlot] =
    // Each direct child <div> that contains a repertoire-title is a film row.
    // The first child is fullrepertoire-desktop (the header); skip divs without
    // a repertoire-title inside.
    contentDiv.children.asScala.toSeq.flatMap { row =>
      Option(row.selectFirst("div.repertoire-title a.on-repertoire"))
        .map(anchor => (anchor.attr("title").trim, anchor.attr("href").trim))
        .filter { case (title, filmUrl) => title.nonEmpty && filmUrl.nonEmpty }
        .toSeq.flatMap { case (title, filmUrl) => rowSlots(row, title, filmUrl, date) }
    }

  // The non-mobile hall grid: the last div.repertoire-hall child.
  // (The mobile version has class "repertoire-hall repertoire-mobile" and
  // lists only room names, not times; we want the plain one.)
  private def rowSlots(row: Element, title: String, filmUrl: String, date: LocalDate): Seq[RawSlot] =
    row.select("div.repertoire-hall:not(.repertoire-mobile)").asScala.toSeq.flatMap { hallDiv =>
      hallDiv.children.asScala.toSeq.zipWithIndex.flatMap { case (col, index) =>
        val hallName = if index < Halls.length then Halls(index) else s"Sala ${index + 1}"
        col.select("span.timeItem").asScala.toSeq.flatMap { span =>
          ScrapeClock.parseHHmm(span.text.trim).map(time => RawSlot(title, filmUrl, LocalDateTime.of(date, time), hallName))
        }
      }
    }
}
