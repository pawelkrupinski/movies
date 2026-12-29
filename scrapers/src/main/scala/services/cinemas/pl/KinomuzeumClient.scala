package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse, ScrapeRuntime}
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.SynopsisProse
import services.cinemas.common.{SingleSiteScraper, OnlyMovieEventsFilter, PageDetails, FilmDetail}
import tools.{HttpFetch, HttpRead}
import tools.RegexText.rx

/**
 * KINOMUZEUM (Muzeum Sztuki Nowoczesnej, Warszawa). The `/pl/repertuar` page is
 * server-rendered as day sections (a header carrying "… DD mmm") followed by a
 * card per screening (title link, time, runtime, poster, booking). Per-film detail
 * pages add year / countries / director / synopsis. Section headers omit the year,
 * so `today` supplies it.
 *
 * The December 2026 rebuild 308s `/pl/repertuar` to `/kino/strony/repertuar` and
 * links a card `/kino/<slug>?term=<screening id>` where the old site linked
 * `/wydarzenia/<slug>`; both shapes are read (the recorded corpus holds the old one),
 * and the film page is the link without its screening's `term`.
 */
class KinomuzeumClient(protected val http: HttpFetch, today: => LocalDate
) extends SingleSiteScraper with PageDetails with OnlyMovieEventsFilter {

  val cinema: Cinema = Kinomuzeum

  private val BaseUrl    = "https://artmuseum.pl"
  private val ListingUrl = s"$BaseUrl/pl/repertuar"
  private val FilmPath   = """/(wydarzenia|kino)/([a-z0-9-]+)""".r
  private val PagePrefix = "/kino/strony/"

  private case class RawSlot(filmPath: String, title: String, dateTime: LocalDateTime, runtime: Option[Int],
                             booking: Option[String], poster: Option[String])

  protected def siteUrl: String = BaseUrl

  protected def fetchUnfiltered()(using ListingLedger): Seq[CinemaMovie] = listing(Jsoup.parse(HttpRead.page(http, ListingUrl)), today)

  /** The listing page's films, its day titles placed against `today`. */
  private def listing(document: Document, today: LocalDate): Seq[CinemaMovie] = {
    var date: Option[LocalDate] = None
    val slots = document.select("div.section_title_small, h3.h4").asScala.toSeq.flatMap { element =>
      if element.hasClass("section_title_small") then { date = KinomuzeumClient.parseDate(element.text, today); Seq.empty }
      else date.toSeq.flatMap(d => cardSlot(element, d))
    }

    // A film can recur under several slugs (a plain screening + a "+ spotkanie"
    // event), all with the same title — group by title so each is one row.
    SlotsToMovies.fold(slots, _.title, s => Showtime(s.dateTime, s.booking, None, Nil), order = SlotsToMovies.MovieOrder.asGrouped) { (_, group, showtimes) =>
      val primary = group.first
      CinemaMovie(
        movie     = Movie(
          title          = primary.title,
          runtimeMinutes = primary.runtime
        ),
        cinema    = cinema,
        posterUrl = group.flatMap(_.poster).headOption,
        filmUrl   = Some(s"$BaseUrl${primary.filmPath}"),
        showtimes = showtimes
      )
    }
  }

  override val detailGroup: String = "kinomuzeum"

  /** Deferred per-film detail fetch — the EnrichDetails task calls this with the
   *  movie's filmUrl (e.g. `https://artmuseum.pl/wydarzenia/<slug>`). None on a
   *  TRANSIENT fetch failure so the task stays stale and is retried rather than
   */
  protected def detailParser: String => FilmDetail = KinomuzeumClient.parseDetail

  private def cardSlot(titleElement: Element, date: LocalDate): Option[RawSlot] = {
    val link  = Option(titleElement.selectFirst("a[href]")).filterNot(_.attr("href").startsWith(PagePrefix))
    val card  = titleElement.parents().asScala.find(p => Option(p.selectFirst("p.allcaps")).isDefined)
    for
      a    <- link
      path <- FilmPath.findPrefixMatchOf(a.attr("href")).map(_.matched.nn) // `.nn`: a match's whole text is never null
      c    <- card
      spans = c.select("p.allcaps span").asScala.toSeq.map(_.text.trim).filter(_.nonEmpty)
      time <- spans.find(KinomuzeumClient.ClockOnly.matches)
      dt   <- KinomuzeumClient.parseTime(date, time)
    yield {
      val title   = a.text.trim
      val runtime = spans.flatMap(ScrapeRuntime.runtimeMinutesIn).headOption
      val booking = Option(c.selectFirst("a[href*=nienumerowane]")).map(_.attr("href")).filter(_.nonEmpty)
      val poster  = Option(c.selectFirst("img[width=320]")).orElse(Option(c.selectFirst("img[src]")))
                      .flatMap(ScrapeImages.largestImageSource)
      RawSlot(path, title, dt, runtime, booking, poster)
    }
  }
}

object KinomuzeumClient {

  /** "10 cze" (abbreviated month) → an absolute date; year from `today`,
   *  rolling forward when the month is already behind us. */
  def parseDate(raw: String, today: LocalDate): Option[LocalDate] =
    ScrapeDates.parseDayMonth(raw).flatMap(ScrapeDates.upcomingMonthDate(_, today))

  private val ClockOnly = rx"""^${ScrapeClock.ClockText}$$"""

  def parseTime(date: LocalDate, time: String): Option[LocalDateTime] =
    ScrapeClock.atClock(date, time)

  private def meta(document: org.jsoup.nodes.Document, label: String): Option[String] =
    document.select("div.meta-data").asScala.find(_.text.toLowerCase(Locale.ROOT).contains(label))
      .flatMap(d => Option(d.selectFirst(".description"))).map(_.text.trim).filter(_.nonEmpty)

  /** The film's synopsis: the old site's `div.block-element.text`, the rebuilt site's
   *  `section.block-element.text`, then `og:description`, the first one of over 20 characters.
   *  Each is tried in turn: an empty `section` block on an old page must not hide its
   *  `og:description`, nor a non-div block's text come before the old page's film text. */
  private def synopsis(document: Document): Option[String] = {
    val blocks = Seq("div.block-element.text .description", "section.block-element.text .description")
      .flatMap(selector => Option(document.selectFirst(selector))).map(SynopsisProse.blockText(_).trim)
    val og = Option(document.selectFirst("meta[property=og:description]")).map(_.attr("content").trim)
    (blocks ++ og).find(_.length > 20)
  }

  def parseDetail(html: String): FilmDetail = {
    val document = Jsoup.parse(html)
    FilmDetail(
      runtimeMinutes = meta(document, "czas trwania").flatMap(ScrapeRuntime.firstNumberIn),
      releaseYear    = meta(document, "rok produkcji").flatMap(s => """(\d{4})""".r.findFirstMatchIn(s).map(_.group(1).nn.toInt)), // `.nn`: the group is mandatory
      countries      = meta(document, "kraj produkcji").toSeq.flatMap(ScraperParse.commaItems),
      director       = meta(document, "reżyseria").toSeq.flatMap(ScraperParse.commaItems),
      synopsis       = synopsis(document),
      posterUrl      = ScrapeImages.ogImage(document),
      // "Język: angielski, napisy polskie" bills the film's Polish subtitles
      format         = meta(document, "język").filter(_.toLowerCase(java.util.Locale.ROOT).contains("napisy polskie")).toList.map(_ => "NAP")
    )
  }
}
