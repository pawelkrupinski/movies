package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeDates, ScraperParse}
import services.cinemas.common.SingleSiteScraper
import services.cinemas.common.SlotsToMovies
import tools.{HttpFetch, HttpRead}

/**
 * OKF Iluzja (Kino Studyjne Iluzja), Częstochowa — the art-house screen of
 * the Ośrodek Kultury Filmowej at Al. NMP 64.  The cinema publishes a
 * server-rendered WordPress schedule at `/repertuar/repertuar-tygodniowy/`,
 * listing the full current week on a single page (no per-day pagination, no
 * JavaScript).
 *
 * Page structure:
 *   - Multiple `div.repertuar-list` blocks, one per day.
 *   - Each block opens with `h2.date-f` carrying the date in Polish long form
 *     ("7 czerwca 2026").  No year is needed from the header because the
 *     site includes the year explicitly.
 *   - Within the block, each `div.box` is one screening:
 *       * `span.time-f` — start time ("HH:MM").
 *       * `div.right h3` — film title, sometimes with an inner `<span>` tag
 *         carrying a programme label ("POWRÓT NA EKRAN") that is stripped by
 *         taking only the h3's own text nodes.
 *       * first `a[href^="https://okf.czest.pl/film/"]` — the cinema-relative
 *         film-detail page URL; carried as `filmUrl`.
 *
 * Booking is via the cinema's generic MSI portal
 * (https://bilety.okf.czest.pl/MSI/mvc/pl) — there are no per-screening
 * booking URLs on the repertoire page, so `bookingUrl` is always `None`.
 *
 * The date is taken directly from the h2 header (year included), so the
 * client needs no "today" to infer it from.
 */
class OkfIluzjaClient(
  http:              HttpFetch,
  override val cinema: Cinema = OkfIluzja
) extends SingleSiteScraper {

  import OkfIluzjaClient.*

  protected def siteUrl: String = BaseUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val html = HttpRead.page(http, WeeklyUrl)
    val document  = Jsoup.parse(html)
    val slots = parseDocument(document)

    // Group by filmUrl (the per-film page slug) so the same title on multiple
    // days collapses into one CinemaMovie with all its showtimes.
    SlotsToMovies.fold(slots, _.filmUrl, s => Showtime(s.dateTime, bookingUrl = None), distinctBy = SlotsToMovies.byTime) { (_, group, showtimes) =>
      val head = group.first
      CinemaMovie(
        movie     = Movie(head.title, releaseYear = head.year, countries = head.countries),
        cinema    = cinema,
        posterUrl = Some(head.posterUrl).filter(_.nonEmpty),
        filmUrl   = Some(head.filmUrl),
        showtimes = showtimes
      )
    }
  }
}

object OkfIluzjaClient {

  val BaseUrl    = "https://okf.czest.pl"
  val WeeklyUrl  = s"$BaseUrl/repertuar/repertuar-tygodniowy/"

  private[cinemas] case class RawSlot(
    title:    String,
    filmUrl:  String,
    posterUrl: String,
    dateTime: LocalDateTime,
    countries: Seq[String] = Seq.empty,
    year:      Option[Int] = None
  )

  private[cinemas] def parseDocument(document: org.jsoup.nodes.Document): Seq[RawSlot] =
    document.select("div.repertuar-list").asScala.toSeq.flatMap { block =>
      val dateOpt = parseBlockDate(block)
      dateOpt match {
        case None       => Seq.empty
        case Some(date) => parseBoxes(block, date)
      }
    }

  /** The `h2.date-f` header of a day block ("7 czerwca 2026") as a date. */
  private def parseBlockDate(block: org.jsoup.nodes.Element): Option[LocalDate] =
    Option(block.selectFirst("h2.date-f")).flatMap(h2 => ScrapeDates.parseDayMonthYear(h2.text))

  /** Parse all `div.box` film cards inside one day block. */
  private def parseBoxes(block: org.jsoup.nodes.Element, date: LocalDate): Seq[RawSlot] =
    block.select("div.box").asScala.toSeq.flatMap { box =>
      // "Szwecja | Francja | Dania, 2025": the countries and the production year, in the title cell's own text
      val (countries, year) = Option(box.selectFirst("div.right div.d")).map(_.ownText.replace('|', ',').trim)
        .map(ScraperParse.productionMeta).getOrElse((Nil, None))
      val timeOpt  = Option(box.selectFirst("span.time-f"))
        .flatMap(element => ScrapeClock.parseHHmm(element.text.trim))
      // Title: use the h3's own text only (ownText strips inner <span> labels)
      val titleOpt = Option(box.selectFirst("div.right h3"))
        .map(_.ownText().trim)
        .filter(_.nonEmpty)
      // Film page URL: first link to an okf.czest.pl/film/ path in the box.
      // We match by checking if the href contains "/film/" rather than using a
      // CSS ^= prefix selector with a full https:// URL (Jsoup can struggle with
      // colons in unquoted CSS attribute selectors).
      val filmUrlOpt = box.select("a[href]").asScala
        .map(_.attr("href").trim)
        .find(h => h.contains(s"$BaseUrl/film/") || h.startsWith("/film/"))
        .map(h => if h.startsWith("/") then BaseUrl + h else h)
        .filter(_.nonEmpty)
      // Poster: img inside the box, from the film-page link
      val posterUrl = Option(box.selectFirst("div.right img[src]"))
        .map(_.attr("src").trim)
        .getOrElse("")

      (titleOpt, filmUrlOpt, timeOpt) match {
        case (Some(title), Some(filmUrl), Some(time)) =>
          Seq(RawSlot(title, filmUrl, posterUrl, LocalDateTime.of(date, time), countries, year))
        case _ => Seq.empty
      }
    }
}
