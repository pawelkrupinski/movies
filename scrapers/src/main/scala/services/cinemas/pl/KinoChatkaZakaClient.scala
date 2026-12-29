package services.cinemas.pl

import java.time.LocalDateTime

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeDates, ScraperParse, SingleSiteScraper}
import services.cinemas.common.{OnlyMovieEventsFilter, SlotsToMovies}
import tools.{HttpFetch, HttpRead, TimeValue}
import tools.RegexText.rx

/**
 * Kino Chatka Żaka — the cinema of the UMCS student-culture centre (Akademickie
 * Centrum Kultury i Mediów "Chatka Żaka", Lublin). It has no standalone
 * repertoire page; its film screenings live in the venue's event calendar
 * (`umcs.pl/pl/kalendarz-wydarzen,9469,…`) alongside the centre's concerts,
 * theatre, kabaret and student events — so this client mixes in
 * [[OnlyMovieEventsFilter]] to drop the non-film rows by title.
 *
 * The calendar is two-layered, server-rendered, no JSON-LD:
 *   - the LIST page groups events under `<h3 class="header-light">DAY, DD.MM.YYYY</h3>`
 *     date headers, one `<div class="box-row">` per event carrying the full
 *     descriptive title in `<h4 class="header">` and a `Więcej` link to the
 *     detail page. The list has the full-year date but NO time.
 *   - each DETAIL page (`…,<slug>,<id>.chtm`) carries the screening's wall-clock
 *     time, director, country, year and runtime in its `<meta name="description">`
 *     (`"DD.MM.YY | day | HH:MM\nTITLE (Original)\nreż. Director, Country Year (NN min)"`,
 *     or since October 2026 the same with no pipes: `"13.10.26 wtorek 18:00\n…"`).
 *
 * So the list gives the date + film identity, the detail gives the time + the
 * cinema metadata. The descriptive list title is `TITLE (Original) reż. Director
 * | NN. Programme banner`; [[KinoChatkaZakaClient.cleanTitle]] reduces it to the
 * bare Polish title (sentence-cased), lifting the original title out.
 *
 * Previously scraped from Filmweb, which had silently gone empty for the venue.
 */
class KinoChatkaZakaClient(http: HttpFetch, override val cinema: Cinema = KinoChatkaZaka)
    extends SingleSiteScraper with OnlyMovieEventsFilter {

  protected def siteUrl: String = KinoChatkaZakaClient.CalendarUrl

  protected def fetchUnfiltered()(using ListingLedger): Seq[CinemaMovie] = {
    val pairs = KinoChatkaZakaClient.parseList(HttpRead.page(http, KinoChatkaZakaClient.CalendarUrl)).flatMap { entry =>
      KinoChatkaZakaClient.parseDetail(HttpRead.page(http, entry.detailUrl)).map(entry -> _)
    }
    KinoChatkaZakaClient.fold(cinema, pairs)
  }
}

object KinoChatkaZakaClient {

  val BaseUrl     = "https://www.umcs.pl"
  // Calendar id 9469 = the Chatka Żaka (ACKiM UMCS) event calendar; `,1.lhtm`
  // is its first/only list page (the venue currently runs a single upcoming
  // programme at a time, so the page number is not load-bearing pagination).
  val CalendarUrl = s"$BaseUrl/pl/kalendarz-wydarzen,9469,1.lhtm"

  /** One event row off the calendar LIST page: its date (read off the section
   *  header), the descriptive title and the detail-page URL. The time is not on
   *  the list — it comes from the detail (see [[Detail]]). */
  private case class ListEntry(date: java.time.LocalDate, rawTitle: String, detailUrl: String)

  /** The per-screening facts the DETAIL page adds to a [[ListEntry]]: the
   *  wall-clock time and the cinema metadata pulled from its meta description. */
  private case class Detail(time: java.time.LocalTime, director: Seq[String], countries: Seq[String], year: Option[Int], runtime: Option[Int])

  // "23.06.2026" off the `<h3>` date header — full year, so no inference.
  private val ListDatePat = """(\d{1,2})\.(\d{1,2})\.(\d{4})""".r
  // The time off the detail meta description's stamp: the `DD.MM.YY` date, then
  // the clock behind a short run of words and punctuation on the same line. The
  // venue has spelled that run three ways — "24.06.26 | środa | 18:00",
  // "13.10.26 wtorek 18:00" (October 2026) and "18.11.26 (środa), godz. 18:00" or
  // "godz: 18:00" (November 2026) — sometimes under a banner line.
  private val DetailTimePat = rx"""\d{1,2}\.\d{1,2}\.\d{2,4}[^\d\n]{1,30}${ScrapeClock.ClockParts}"""
  // The detail meta's "reż. Director[, Director…], Country[/Country…] Year (NN min)"
  // line: the countries are the last comma field before the year.
  private val DetailMetaPat = """(?s)reż\.\s*(.+?),\s*([^(),]+?)\s+(\d{4})\s*\((\d+)\s*min\)""".r
  // A trailing "(Original title)" segment on the descriptive list title.
  private val OriginalTitlePat = """^(.*?)\s*\(([^)]+)\)\s*$""".r

  private def parseList(html: String): Seq[ListEntry] = {
    val document = Jsoup.parse(html, BaseUrl)

    // The list is a flat sibling stream: a `<h3>` date header, then the
    // `.box-row` events under it, then the next header. Walk the whole list
    // container's children in order, carrying the most recent date forward.
    ScrapeDates.underDayHeaders(document.select("h3.header-light, div.box-row").asScala) {
      case h3 if h3.tagName == "h3" =>
        ListDatePat.findFirstMatchIn(h3.text)
          .flatMap(m => TimeValue.of(java.time.LocalDate.of(m.group(3).nn.toInt, m.group(2).nn.toInt, m.group(1).nn.toInt))) // `.nn`: the groups read here are mandatory
    } { (el, date) =>
      for
        title <- Option(el.selectFirst("h4.header")).map(_.text.trim).filter(_.nonEmpty)
        link  <- Option(el.selectFirst("div.link a[href]")).map(_.attr("abs:href")).filter(_.nonEmpty)
      yield ListEntry(date, title, link)
    }
  }

  private def parseDetail(html: String): Option[Detail] = {
    val description = Option(Jsoup.parse(html).selectFirst("meta[name=description]")).map(_.attr("content")).getOrElse("")
    DetailTimePat.findFirstMatchIn(description).flatMap { t =>
      ScrapeClock.clockAt(t, 1).map { time =>
        val meta = DetailMetaPat.findFirstMatchIn(description)
        Detail(
          time      = time,
          director  = meta.map(m => splitList(m.group(1).nn)).getOrElse(Seq.empty), // `.nn`: the group is mandatory
          countries = meta.map(m => m.group(2).nn.split('/').map(_.trim).filter(_.nonEmpty).toSeq).getOrElse(Seq.empty), // `.nn`: the group is mandatory
          year      = meta.map(_.group(3).nn.toInt), // `.nn`: the group is mandatory
          runtime   = meta.map(_.group(4).nn.toInt) // `.nn`: the group is mandatory
        )
      }
    }
  }

  /** Fold (list entry, detail) pairs into title-sorted [[CinemaMovie]]s, one per
   *  cleaned title. The descriptive list title is the verbatim source title
   *  ([[Movie.rawTitle]]); [[cleanTitle]] reduces it to the display title. */
  private def fold(cinema: Cinema, pairs: Seq[(ListEntry, Detail)]): Seq[CinemaMovie] =
    SlotsToMovies.fold(
      pairs,
      (pair: (ListEntry, Detail)) => cleanTitle(pair._1.rawTitle).title,
      (pair: (ListEntry, Detail)) => Showtime(LocalDateTime.of(pair._1.date, pair._2.time), Some(pair._1.detailUrl))
    ) { (_, group, showtimes) =>
      val (entry, detail) = group.first
      val parsed          = cleanTitle(entry.rawTitle)
      CinemaMovie(
        movie     = Movie(
          title          = parsed.title,
          runtimeMinutes = detail.runtime,
          releaseYear    = detail.year,
          countries      = detail.countries,
          originalTitle  = parsed.original,
          rawTitle       = Some(entry.rawTitle)
        ),
        cinema    = cinema,
        // no posterUrl: the calendar exposes only the venue logo, no film poster
        filmUrl   = Some(entry.detailUrl),
        director  = detail.director,
        showtimes = showtimes
      )
    }

  private case class CleanTitle(title: String, original: Option[String])

  /** Reduce the descriptive calendar title to the bare Polish display title.
   *  The source form is `"TITLE (Original) reż. Director | NN. Programme banner"`
   *  (some segments optional): drop the ` | …` programme banner, drop the
   *  trailing `reż. …` directors, lift a trailing `(Original)` into its own
   *  field, then sentence-case the ALL-CAPS title the calendar publishes. */
  private def cleanTitle(raw: String): CleanTitle = {
    val withoutBanner   = raw.split('|').headOption.getOrElse("").trim
    val withoutDirector = withoutBanner.replaceAll("""(?i)\s*reż\..*$""", "").trim
    val (title, original) = withoutDirector match {
      case OriginalTitlePat(t, orig) => (t.nn.trim, Some(orig.nn.trim)) // `.nn`: the pattern's groups bound here are mandatory
      case t                         => (t, None)
    }
    CleanTitle(ScraperParse.sentenceCase(title), original.map(_.trim).filter(_.nonEmpty))
  }

  private def splitList(s: String): Seq[String] =
    s.split(',').map(_.trim).filter(_.nonEmpty).toSeq
}
