package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime, Period}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import services.cinemas.common.{AgeRating, ListingLedger, ListingPages, ScrapeClock, ScrapeDates, ScrapeImages, ScrapeRuntime, ScraperParse, SingleSiteScraper, SynopsisProse}
import services.cinemas.common.{SlotsToMovies}
import tools.{HttpFetch, HttpRead}

/**
 * Kino Promień (Dom Kultury, Tuchów) — its repertoire at
 * `kinotuchow.pl/repertuar/` is a two-level WordPress ("Moview" theme) site:
 *   - the listing page is a poster grid, one `h4.movie-title > a[href]` per
 *     film, linking to that film's `kinotuchow.pl/movie/<slug>/` detail page;
 *   - the detail page holds the schedule as FREE TEXT inside the `<ul>` that
 *     follows the `<strong>Seanse:</strong>` heading, e.g.
 *       `12 czerwca godz. 17:00`              (single day, single time)
 *       `14 – 15 czerwca godz. 17:00`         (a day RANGE, single time)
 *       `19 – 23 czerwca godz. 10:00*, 15:00, 17:00`  (range × times)
 *
 * There is no AJAX/JSON/JSON-LD feed and no per-screening booking link — the
 * dates and times are only ever this Polish free text, and the dates carry no
 * YEAR (the page just spells "czerwca"). So we:
 *   1. fetch the listing, collect every detail-page URL;
 *   2. fetch each detail page, parse its `Seanse:` lines into `LocalDate`s
 *      (expanding `14 – 15 czerwca` into both days) × `LocalTime`s (the
 *      comma-separated `godz.` list, ignoring `*` group-screening markers);
 *   3. infer the year from `today` (this year unless that lands over a month
 *      in the past, e.g. a December page seen in January, then roll forward)
 *      and keep only screenings on/after `today`.
 *
 * The page's sidebar and hero also state the genres, running time, countries, the Polish release year ("Data wydania":
 * an upper bound only), the poster and the age; the "OPIS FILMU:" paragraph is the synopsis (the ticket prices and
 * box-office hours that follow sit in lists of their own). It names no director (its "Scenariusz" is the writer).
 */
class KinoPromienClient(
  http:        HttpFetch,
  override val cinema: Cinema = KinoPromien,
  today:       => LocalDate
) extends SingleSiteScraper {

  import KinoPromienClient.*

  protected def siteUrl: String = RepertoireUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val day        = today
    val detailUrls = filmUrls(HttpRead.page(http, RepertoireUrl))
    val slots = ListingPages.readMore("promien-films", detailUrls, identity)(url => HttpRead.page(http, url)).flatMap { (url, html) =>
      val page = parseDetail(html, day)
      page.dateTimes.map(dt => (page, dt, url))
    }

    SlotsToMovies.fold(
      slots.filter(_._1.title.nonEmpty),
      keyOf      = _._1.title,
      showtimeOf = { case (_, dt, _) => Showtime(dt, None) },
      distinctBy = SlotsToMovies.byTime
    ) { (title, group, showtimes) =>
      val page = group.first._1
      CinemaMovie(
        movie     = Movie(title, runtimeMinutes = page.runtime, countries = page.countries, genres = page.genres,
                          releaseYearUpperBound = page.releaseYear),
        cinema    = cinema,
        posterUrl = page.poster,
        filmUrl   = group.map(_._3).headOption,
        synopsis  = page.synopsis,
        ageRating = page.ageRating,
        showtimes = showtimes
      )
    }
  }
}

object KinoPromienClient {

  val BaseUrl       = "https://kinotuchow.pl"
  val RepertoireUrl = s"$BaseUrl/repertuar/"

  /** A `Seanse:` line: an optional `<day>` (or `<day> – <day>` range), a Polish
   *  genitive month, then `godz.` and a comma-list of times. The time list is
   *  captured raw and re-split on `,` (each time may carry a trailing `*`
   *  group-screening marker, which `parseHHmm` ignores). */
  private val ScreeningLine =
    """(\d{1,2})(?:\s*[–—-]\s*(\d{1,2}))?\s+([a-ząćęłńóśźż]+)\s+godz\.?\s*([\d:*,\s]+)""".r

  /** The trailing ` (YYYY)` release-year tag on a detail-page heading. */
  private val TitleYearSuffix = """\s*\(\d{4}\)\s*$""".r

  /** Every detail-page URL on the listing page (one per film in the grid). */
  private[cinemas] def filmUrls(html: String): Seq[String] =
    Jsoup.parse(html, BaseUrl)
      .select("h4.movie-title a[href]").asScala.toSeq
      .map(_.attr("abs:href"))
      .filter(_.contains("/movie/"))
      .distinct

  /** One detail page: the hero heading's title, the screenings (every `Seanse:` line expanded to day × time, year
   *  inferred from `today`, kept only on/after `today`) and the film facts the page prints. `releaseYear` is the page's
   *  "Data wydania" (the Polish release, so it only bounds the year from above). */
  private[cinemas] final case class DetailPage(title: String, dateTimes: Seq[LocalDateTime], runtime: Option[Int],
      countries: Seq[String], genres: Seq[String], releaseYear: Option[Int], poster: Option[String],
      synopsis: Option[String], ageRating: Option[String])

  private val AgeYears = """(\d{1,2})\s*lat""".r

  private[cinemas] def parseDetail(html: String, today: LocalDate): DetailPage = {
    val document = Jsoup.parse(html, BaseUrl)
    val title    = titleOf(document)
    val dateTimes = seanseLines(document)
      .flatMap(line => screeningsOf(line, today))
      .filter(!_.toLocalDate.isBefore(today))
      .distinct
    val facts = factsOf(document)
    DetailPage(
      title       = title,
      dateTimes   = dateTimes,
      runtime     = Option(document.selectFirst("span.movie-duration")).flatMap(el => ScrapeRuntime.hoursMinutesRuntime(el.text)),
      countries   = ScraperParse.labelledItems(facts, "produkcja"),
      genres      = ScraperParse.genreNames(ScraperParse.labelledItems(facts, "gatunek")),
      releaseYear = facts.get("data wydania").flatMap(ScraperParse.yearIn),
      poster      = Option(document.selectFirst("div.item-img img.wp-post-image")).flatMap(ScrapeImages.largestImageUrl),
      synopsis    = synopsisOf(document),
      ageRating   = facts.get("ograniczenie wiekowe").flatMap(AgeYears.findFirstMatchIn).flatMap(m => AgeRating.normalize(s"${m.group(1)}+"))
    )
  }

  /** The sidebar's "Label: value" list, keyed by the lower-cased label. */
  private def factsOf(document: Document): Map[String, String] =
    document.select("div.details-wrapper li.common-list").asScala.toSeq.flatMap { item =>
      Option(item.selectFirst("span")).map(label =>
        label.text.trim.stripSuffix(":").trim.toLowerCase(Locale.ROOT) -> item.ownText.trim)
    }.filter(_._2.nonEmpty).toMap

  /** The "OPIS FILMU:" paragraph's prose, without its label (the ticket prices that follow sit in their own list). */
  private def synopsisOf(document: Document): Option[String] =
    Option(document.selectFirst("div.moview-details-text p:has(strong:containsOwn(OPIS FILMU))")).map { p =>
      SynopsisProse.cleanSynopsis(p, "strong").trim
    }.filter(_.nonEmpty)

  /** The film title from the detail page's hero heading (`div.moview-info >
   *  h1`, e.g. "Toy Story 5 (2026)"); the page's other `<h1>` is the navbar
   *  brand logo. The trailing ` (YYYY)` release-year tag is dropped so the
   *  title matches the other sources. */
  private def titleOf(document: Document): String =
    Option(document.selectFirst("div.moview-info h1"))
      .map(h => TitleYearSuffix.replaceFirstIn(h.text.trim, ""))
      .getOrElse("")

  /** The text of each line under the `<strong>Seanse:</strong>` heading. The
   *  showtimes live in the `<ul>` that follows the `<p>` carrying "Seanse:";
   *  `<br>`-separated lines render as separate text fragments, so we split the
   *  `<li>` text on newlines and let the per-line regex pick out date lines. */
  private def seanseLines(document: Document): Seq[String] = {
    val seanseHeading = document.select("p:contains(Seanse)").asScala.headOption
    val list = seanseHeading.flatMap(p => Option(p.nextElementSibling)).filter(_.tagName == "ul")
    list.toSeq.flatMap { ul =>
      ul.select("li").asScala.toSeq.flatMap { li =>
        li.wholeText.split("\n").map(_.trim).filter(_.nonEmpty)
      }
    }
  }

  /** Expand one `Seanse:` line into every (day in range) × (time in the
   *  `godz.` list) screening, with the year inferred from `today`. */
  private def screeningsOf(line: String, today: LocalDate): Seq[LocalDateTime] =
    ScreeningLine.findFirstMatchIn(line).toSeq.flatMap { m =>
      val startDay = m.group(1).nn.toInt // `.nn`: the group is mandatory
      val endDay   = Option(m.group(2)).map(_.toInt).getOrElse(startDay)
      val month    = ScrapeDates.PolishMonths.get(m.group(3).nn.toLowerCase(Locale.ROOT)) // `.nn`: the group is mandatory
      val times    = m.group(4).nn.split(",").iterator.flatMap(ScrapeClock.parseHHmm).toSeq // `.nn`: the group is mandatory
      for
        mth  <- month.toSeq
        day  <- startDay to endDay
        date <- inferredDate(day, mth, today).toSeq
        time <- times
      yield LocalDateTime.of(date, time)
    }

  /** A `LocalDate` for `(day, month)` with the year inferred from `today`: this
   *  year unless that lands more than a month in the past (a December page seen
   *  in January), in which case roll to next year. */
  private def inferredDate(day: Int, month: Int, today: LocalDate): Option[LocalDate] =
    ScrapeDates.monthDay(day, month).flatMap(ScrapeDates.upcomingDate(_, today, Period.ofMonths(1)))
}
