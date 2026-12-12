package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import services.cinemas.common.{FilmPageCard, ListingPageScraper, SlotsToMovies, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse}
import tools.HttpFetch

/**
 * Kino Roma (Zabrze) — run by Miejski Ośrodek Kultury. The repertoire page at
 * `/repertuar` is server-rendered: each upcoming screening is a separate
 * `div.poster-box` card holding exactly one date + one time + the film title.
 * Films with multiple screenings appear as multiple cards.
 *
 * Within each card:
 *  - `div.big-date` → date in `DD.MM` format (no year).
 *  - `div.hour`     → time as "godz. HH:MM".
 *  - `a.film-title` → film title text + relative URL `/repertuar/<slug>`.
 *  - `img.img-responsive[src]` → poster image.
 *
 * There are no per-screening booking links on this page (the cinema uses a
 * separate contact/reservation system), so `bookingUrl` is always `None`.
 *
 * The year is inferred from `today` the same way as `KinoZorzaClient`:
 * a `DD.MM` date more than 60 days in the past belongs to next year.
 */
class KinoRomaClient(
  http:             HttpFetch,
  override val cinema: Cinema,
  today:            => LocalDate
) extends ListingPageScraper(http, KinoRomaClient.RepertoireUrl, KinoRomaClient.BaseUrl) {

  import KinoRomaClient._

  protected def parsePage(html: String): Seq[CinemaMovie] =
    SlotsToMovies.byFilmPage(parseDocument(Jsoup.parse(html), today), cinema, slug => s"$BaseUrl/repertuar/$slug")
}

object KinoRomaClient {

  val BaseUrl       = "https://www.kinoroma.zabrze.pl"
  val RepertoireUrl = s"$BaseUrl/repertuar"

  private val SlugPat     = """/repertuar/([^/?]+)""".r
  private val YearPat     = """\b(?:19|20)\d{2}\b""".r

  private[cinemas] def parseDocument(document: Document, today: LocalDate): Seq[FilmPageCard] =
    document.select("div.poster-box").asScala.toSeq.flatMap { box =>
      val dateText  = Option(box.selectFirst("div.big-date")).map(_.text.trim).getOrElse("")
      val hourText  = Option(box.selectFirst("div.hour")).map(_.text.trim).getOrElse("")
      val titleElement   = Option(box.selectFirst("a.film-title"))
      val title     = titleElement.map(_.text.trim).filter(_.nonEmpty)
      val filmSlug  = titleElement.flatMap(a => SlugPat.findFirstMatchIn(a.attr("href")).map(_.group(1)))
      val posterUrl = Option(box.selectFirst("img.img-responsive[src]")).flatMap(ScrapeImages.largestImageSource)
      // Each card carries the production year in its own `div.year` cell,
      // separate from the screening's `div.big-date` (which has no year).
      val year      = Option(box.selectFirst("div.year")).map(_.text.trim)
                        .flatMap(t => YearPat.findFirstMatchIn(t).map(_.matched.toInt))

      // "Dramat , Obyczajowy" / "gangsterski, dramat, komedia" in the poster box's category cell
      val genres = ScraperParse.genreNames(Option(box.selectFirst("div.category")).map(_.text).toSeq.flatMap(ScraperParse.commaItems))

      for {
        t    <- title
        slug <- filmSlug
        date <- parseDate(dateText, today)
        time <- ScrapeClock.parseHHmm(hourText)
      } yield FilmPageCard(t, slug, LocalDateTime.of(date, time), posterUrl, year, genres)
    }

  /** "DD.MM" → LocalDate; if the date would be more than 60 days in the past,
   *  assume next year (handles December → January page-turn). */
  private[cinemas] def parseDate(text: String, today: LocalDate): Option[LocalDate] =
    ScrapeDates.parseNumericDayMonth(text).flatMap(ScrapeDates.upcomingDate(_, today))
}
