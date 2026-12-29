package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime, LocalTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.ScrapeClock
import services.cinemas.common.{AgeRating, ListingFacts, ListingLedger, ListingPages, OnlyMovieEventsFilter, ScrapeDates, ScrapedSlot, SingleSiteScraper, SlotsToMovies, SynopsisProse}
import services.titles.FormatTags
import tools.{HttpFetch, HttpRead}

/**
 * Kino Sokół (Sokółka). Its repertoire at `kinosokolka.pl/repertuar/` is a
 * WordPress page built with the "MEC" (Modern Events Calendar) plugin, rendered
 * as a monthly calendar grid. Each day cell (`dt.mec-calendar-day[data-mec-cell=
 * "YYYYMMDD"]`) holds one anchor per screening series:
 *   - `a.event-single-link-novel[href]` → the film's MEC detail page, reused
 *     across every date the series runs
 *   - `h4.mec-event-title`              → the (ALL-CAPS) film title
 *   - `span.mec-label-normal`           → version labels ("2D", "Dubbing",
 *     "Napisy", an age tag) → [[Showtime.format]] tokens
 *
 * The grid carries the DATE but NOT the time — MEC only renders `HH:MM` on each
 * series' detail page (`<abbr class="mec-events-abbr">18:00 - 19:50</abbr>`), so
 * we fetch the listing, then each detail page in parallel and read the start
 * time off it. One detail page = one start time, applied to every grid date of
 * that series. (The detail-page JSON-LD `startDate` is date-only, so it can't
 * supply the time; the grid's per-date coverage plus the detail page's time is
 * the only complete source.)
 *
 * Previously scraped from biletyna.pl, which no longer carries the venue's film
 * repertoire. A municipal venue whose listing can also carry non-film events,
 * so the non-movie title filter is mixed in.
 */
class KinoSokolSokolkaClient(http: HttpFetch, override val cinema: Cinema = KinoSokolSokolka)
    extends SingleSiteScraper with OnlyMovieEventsFilter {

  import KinoSokolSokolkaClient.*

  protected def siteUrl: String = RepertoireUrl

  protected def fetchUnfiltered()(using ListingLedger): Seq[CinemaMovie] = {
    val series = parseGrid(HttpRead.page(http, RepertoireUrl))
    val urls   = series.map(_.detailUrl).distinct

    val detailByUrl = ListingPages.readMore("kino-sokolka", urls, identity[String], timeout = ListingPages.SlowPageTimeout) { url =>
      Option(HttpRead.page(http, url)).map(parseDetail)
    }.toMap

    val slots = series.flatMap { s =>
      detailByUrl.get(s.detailUrl).flatten.toSeq.flatMap { detail =>
        detail.time.toSeq.flatMap { time =>
          s.dates.map(date => ScrapedSlot(s.title, LocalDateTime.of(date, time), Some(s.detailUrl), Some(s.detailUrl), format = s.format,
                                          facts = ListingFacts(ageRating = s.ageRating, synopsis = detail.synopsis)))
        }
      }
    }

    SlotsToMovies.basic(slots, cinema)
  }
}

object KinoSokolSokolkaClient {

  val BaseUrl       = "https://kinosokolka.pl"
  val RepertoireUrl = s"$BaseUrl/repertuar/"

  /** "YYYYMMDD" as the calendar cell stamps the day. */
  private val CellDate = """(\d{4})(\d{2})(\d{2})""".r

  /** One screening series off the grid: a single detail page run across one or
   *  more calendar dates, all sharing the labels and (detail-page) time. */
  private case class Series(title: String, dates: Seq[LocalDate], detailUrl: String, format: List[String], ageRating: Option[String])

  /**
   * Collapse the calendar grid into one [[Series]] per detail page. A series'
   * anchor repeats across every day cell it runs in (same `href`); we gather
   * those cells' dates under the URL and keep the title/labels from the first.
   */
  private def parseGrid(html: String): Seq[Series] = {
    val document = Jsoup.parse(html, BaseUrl)

    case class Cell(date: LocalDate, title: String, url: String, format: List[String], ageRating: Option[String])

    val cells = document.select("dt.mec-calendar-day[data-mec-cell]").asScala.toSeq.flatMap { cell =>
      val date = CellDate.findFirstMatchIn(cell.attr("data-mec-cell"))
        .flatMap(m => ScrapeDates.date(m.group(1).nn.toInt, m.group(2).nn.toInt, m.group(3).nn.toInt)) // `.nn`: the groups read here are mandatory
      date.toSeq.flatMap { d =>
        cell.select("a.event-single-link-novel").asScala.toSeq.flatMap { a =>
          for
            title <- Option(a.selectFirst("h4.mec-event-title")).map(_.text.trim).filter(_.nonEmpty)
            url   <- Option(a.attr("abs:href")).filter(_.nonEmpty)
          yield Cell(d, title, url, formatTokens(a), ageOf(a))
        }
      }
    }

    cells.groupBy(_.url).toSeq.flatMap { case (url, group) =>
      group.headOption.map(first =>
        Series(first.title, group.map(_.date).distinct.sorted, url, first.format, first.ageRating))
    }
  }

  /** The version labels MEC stamps on a screening ("2D", "Dubbing", "Napisy",
   *  plus a "Od N lat" age rating) mapped to the app's [[Showtime.format]]
   *  tokens. Unknown labels (the age tag) yield nothing. */
  private def formatTokens(anchor: Element): List[String] =
    anchor.select("span.mec-label-normal").asScala.toList
      .flatMap(l => FormatTags.FormatToken.get(l.text.trim.toLowerCase(Locale.ROOT)))
      .distinct

  /** The "Od N lat" label MEC stamps on a screening, as the minimum age "N+". */
  private def ageOf(anchor: Element): Option[String] =
    anchor.select("span.mec-label-normal").asScala.iterator.flatMap(l => AgeRating.polishMinimumAge(l.text)).nextOption()

  /** What a MEC detail page tells: the screening start time ("Godzina" row, `<abbr class="mec-events-abbr">18:00 - 19:50`,
   *  its first `HH:mm`; `None` when absent) and the film's description. */
  private case class Detail(time: Option[LocalTime], synopsis: Option[String])

  private def parseDetail(html: String): Detail = {
    val page = Jsoup.parse(html, BaseUrl)
    Detail(
      time     = page.select("abbr.mec-events-abbr").asScala.flatMap(el => ScrapeClock.parseHHmm(el.text)).headOption,
      synopsis = Option(page.selectFirst("div.mec-single-event-description")).map(SynopsisProse.blockText(_).trim).filter(_.length > 20))
  }
}
