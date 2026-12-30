package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime, LocalTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ListingLedger, ScrapeDates, SingleSiteScraper}
import services.cinemas.common.ScraperParse
import tools.{HttpFetch, HttpRead}

/**
 * DKF Rumcajs (Częstochowa) — a Dyskusyjny Klub Filmowy (film discussion club)
 * that screens roughly WEEKLY, on Mondays at 18:00 (the venue states its own
 * cadence as "DKF Rumcajs Częstochowa w poniedziałki o 18.00"). Because the
 * programme is sparse, the site is a WordPress blog: each month is a single
 * post titled "DKF RUMCAJS zaprasza na filmy – <month> <year>", listed
 * newest-first in the `repertuar` category. We:
 *   1. fetch `/category/repertuar` and take the first `h2.entry-title a` with
 *      that title: a post about a single film, with no screening date, can sit
 *      above it (2026-12-21);
 *   2. fetch that post and parse its `div.entry-content`. Between seasons the
 *      newest programme is months old, and once its last screening is past the
 *      club lists nothing.
 *
 * Inside a post each film is introduced by a bold/italic header paragraph
 * `<p><strong><em>D.MM Title (Sala …)</em></strong></p>`:
 *   - the leading `D.MM` is the screening day+month (NO year on the line — the
 *     year comes from the post title/slug "… <year>");
 *   - there is NO time on the line — every DKF screening is the venue-wide
 *     18:00 default;
 *   - a trailing "(Sala …)" names the room and is dropped from the title;
 *   - the paragraphs that follow, up to the next header, carry "Reżyseria:",
 *     "Obsada:" and a free-text synopsis. The venue takes no online bookings.
 */
class KinoDKFRumcajsClient(
  http:  HttpFetch,
  override val cinema: Cinema = KinoDKFRumcajs,
  today: => LocalDate
) extends SingleSiteScraper {

  import KinoDKFRumcajsClient.*

  protected def siteUrl: String = RepertoireUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] =
    currentMonthPostUrl(HttpRead.page(http, RepertoireUrl))
      .map(url => unlessOver(parsePost(HttpRead.page(http, url), cinema, today), today))
      .getOrElse(Seq.empty)
}

object KinoDKFRumcajsClient {

  val BaseUrl       = "https://www.rumcajs.czest.pl"
  val RepertoireUrl = s"$BaseUrl/category/repertuar"

  /** Every screening is the venue's fixed Monday 18:00 slot — the lines carry
   *  no time of their own. */
  private val ScreeningTime = LocalTime.of(18, 0)

  // "1.06 Title (Sala …)" — day, month, then the title (room tag stripped below).
  private val HeaderPat = """^\s*(\d{1,2})\.(\d{1,2})\s+(.+)$""".r
  private val YearPat   = """\b(20\d{2})\b""".r
  private val RoomPat   = """\s*\(\s*[Ss]ala[^)]*\)\s*$""".r
  private val DirectorPat = """(?i)^Re[zż]yseria:\s*(.+)$""".r
  private val CastPat     = """(?i)^Obsada:\s*(.+)$""".r

  private case class RawFilm(
    title:    String,
    date:     LocalDate,
    director: Seq[String],
    cast:     Seq[String],
    synopsis: Option[String]
  )

  // "DKF RUMCAJS zaprasza na filmy – czerwiec 2026"
  private val ProgrammeTitlePat = """(?i)zaprasza\s+na\s+film""".r

  /** The newest monthly programme in the repertoire category, past any post that is not one. */
  private[cinemas] def currentMonthPostUrl(indexHtml: String): Option[String] =
    Jsoup.parse(indexHtml, BaseUrl).select("h2.entry-title a[href]").asScala
      .find(link => ProgrammeTitlePat.findFirstIn(link.text).isDefined)
      .map(_.attr("abs:href"))
      .filter(_.nonEmpty)

  /** A programme with a screening from `today` on, whole; a finished one is no listing: June's, read as content until
   *  December, kept a dark venue out of `CinemaContentCensus`'s stale count. */
  private def unlessOver(programme: Seq[CinemaMovie], today: LocalDate): Seq[CinemaMovie] =
    if programme.exists(_.showtimes.exists(!_.dateTime.toLocalDate.isBefore(today))) then programme else Seq.empty

  private[cinemas] def parsePost(html: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html, BaseUrl)
    val year     = postYear(document).getOrElse(today.getYear)
    val content  = Option(document.selectFirst("div.entry-content")).getOrElse(document.body)

    parseFilms(content, year).sortBy(film => (film.date.atTime(ScreeningTime), film.title)).map { film =>
      CinemaMovie(
        movie     = Movie(film.title),
        cinema    = cinema,
        synopsis  = film.synopsis,
        cast      = film.cast,
        director  = film.director,
        showtimes = Seq(Showtime(LocalDateTime.of(film.date, ScreeningTime), bookingUrl = None))
      )
    }
  }

  /** Year from the post title (e.g. "… czerwiec 2026"), so a `D.MM` line with no
   *  year resolves correctly. */
  private def postYear(document: Element): Option[Int] =
    Option(document.selectFirst("h1.entry-title, h1, title"))
      .map(_.text)
      .flatMap(t => YearPat.findFirstMatchIn(t).map(_.group(1).nn.toInt)) // `.nn`: the group is mandatory

  /** Walk the entry-content paragraphs: a bold+italic "D.MM Title (Sala …)"
   *  paragraph opens a film; the paragraphs until the next such header are its
   *  director / cast / synopsis. */
  private def parseFilms(content: Element, year: Int): Seq[RawFilm] = {
    val paragraphs = content.select("p").asScala.toSeq

    // Each header paragraph (a `D.MM Title` line), read once, with its index — films span from one
    // header up to (but not including) the next.
    val headers = paragraphs.zipWithIndex.flatMap { case (p, i) => headerOf(p, year).map(i -> _) }

    headers.zipWithIndex.flatMap { case ((start, (title, date)), h) =>
      val end  = headers.lift(h + 1).fold(paragraphs.length)(_._1)
      val body = paragraphs.slice(start + 1, end)
      Some(RawFilm(
        title    = title,
        date     = date,
        director = peopleAfter(body, DirectorPat),
        cast     = peopleAfter(body, CastPat),
        synopsis = synopsisOf(body)
      ))
    }
  }

  /** A `(title, date)` when the paragraph is a film header — its first line is
   *  emphasised and matches "D.MM …". The room tag "(Sala …)" is stripped. */
  private def headerOf(p: Element, year: Int): Option[(String, LocalDate)] = {
    val emphasised = Option(p.selectFirst("strong em, em strong")).isDefined
    if !emphasised then None
    else HeaderPat.findFirstMatchIn(p.text.trim).flatMap { m =>
      val rawTitle = RoomPat.replaceFirstIn(m.group(3).nn.trim, "").trim // `.nn`: the group is mandatory
      ScrapeDates.date(year, m.group(2).nn.toInt, m.group(1).nn.toInt) // `.nn`: the groups read here are mandatory
        .filter(_ => rawTitle.nonEmpty)
        .map(date => (rawTitle, date))
    }
  }

  /** Names off a "Reżyseria: A, B" / "Obsada: A, B, C" line, split on commas. */
  private def peopleAfter(body: Seq[Element], pat: scala.util.matching.Regex): Seq[String] =
    body.iterator
      .map(_.text.trim)
      .flatMap(pat.findFirstMatchIn)
      .map(_.group(1).nn) // `.nn`: the group is mandatory
      .toSeq.headOption.toSeq
      .flatMap(ScraperParse.commaItems)

  /** The synopsis is the first substantial plain paragraph (not a Reżyseria/
   *  Obsada/Scenariusz metadata line, not the country/runtime footer). */
  private def synopsisOf(body: Seq[Element]): Option[String] =
    body.map(_.text.trim).find(t => t.length > 60 && !MetadataLine.findFirstIn(t).isDefined)

  private val MetadataLine = """(?i)^(Re[zż]yseria|Scenariusz|Obsada|DRAMAT|KOMEDIA|prod\.)""".r
}
