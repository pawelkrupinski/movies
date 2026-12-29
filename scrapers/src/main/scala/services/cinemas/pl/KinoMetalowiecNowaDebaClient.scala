package services.cinemas.pl

import java.text.Normalizer
import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{ListingPageScraper, SlotsToMovies, ScrapeClock, ScrapeDates, ScrapeImages, ScrapeRuntime, ScraperParse}
import tools.HttpFetch
import tools.RegexText.rx

/**
 * Kino Metalowiec, run by Samorządowy Ośrodek Kultury w Nowej Dębie. Its
 * programme is one WordPress/Elementor post, `/repertuar-kina-metalowiec/`, in two
 * parts that must be joined:
 *
 *   - THE SCHEDULE — a sidebar text widget (`aside p`), one `<br>`-separated run
 *     per day: a `<strong>26 września</strong>` header (no year; since 2026-12 followed by
 *     `<strong>(sobota)</strong>`, its weekday), then
 *     `15:30 Asterix i Obelix. Misja Kleopatra` lines. This is the only place a
 *     screening has a TIME, so it alone decides which films and showtimes are
 *     emitted. Some titles link to their Filmweb page
 *     (`filmweb.pl/film/Mistyczka-2026-10125135`), whose slug carries the
 *     production year; the widget's copy-pasted markup sometimes wraps one film's
 *     link around another's (`<a Historie…><a Mistyczka>Mistyczka</a></a>`), so a
 *     year is only taken from a link whose own text is the film.
 *   - THE FILM BLOCKS — the post body, films separated by Elementor divider
 *     widgets. A block is a shouted title (`<p><strong>MISTYCZKA</strong></p>`),
 *     a poster image, a details widget (`DATA WYŚWIETLANIA W KINIE METALOWIEC:`
 *     day list, `OPIS FILMU:`, `GATUNEK:`, `CZAS TRWANIA: 90 min.`,
 *     `OGRANICZENIE WIEKOWE: 12+`) and a YouTube video widget. The day lists have
 *     no times, so the blocks only enrich the schedule's films (joined on the
 *     title's letters and digits: the schedule's `Asterix i Obelix. Misja
 *     Kleopatra` is the block's `ASTERIX I OBELIX: MISJA KLEOPATRA`). A block
 *     without a title (a poster-only heading) is skipped rather than guessed.
 *
 * The schedule is the week in progress; films announced further ahead appear
 * only as blocks with dates but no times until the schedule reaches their week. Tickets are
 * sold at the box office only, so no booking URL is surfaced.
 */
class KinoMetalowiecNowaDebaClient(
  http:  HttpFetch,
  override val cinema: Cinema = KinoMetalowiecNowaDeba,
  today: => LocalDate
) extends ListingPageScraper(http, KinoMetalowiecNowaDebaClient.RepertoireUrl, KinoMetalowiecNowaDebaClient.RepertoireUrl) {
  protected def parsePage(html: String): Seq[CinemaMovie] =
    KinoMetalowiecNowaDebaClient.parse(html, today, cinema)
}

object KinoMetalowiecNowaDebaClient {

  val RepertoireUrl = "https://www.soknowadeba.pl/repertuar-kina-metalowiec/"

  private val DayHeader    = """^(\d{1,2})\s+(\p{L}+)(?:\s*\(\p{L}+\))?$""".r   // "12 grudnia", or "12 grudnia (sobota)"
  private val Screening    = rx"""^(${ScrapeClock.ClockText})\s+(.+)$$"""
  private val AgeYears     = """(\d+)\s*\+""".r
  private val YouTubeUrl   = """"youtube_url":"([^"]+)"""".r
  private val DetailsMark  = "DATA WYŚWIETLANIA"
  // The film block's `<strong>` field labels, upper-cased as parsed.
  private val SynopsisLabel = "OPIS FILMU"
  private val GenreLabel    = "GATUNEK"
  private val RuntimeLabel  = "CZAS TRWANIA"
  private val AgeLabel      = "OGRANICZENIE WIEKOWE"

  private case class RawSlot(title: String, dateTime: LocalDateTime)

  private case class FilmBlock(
    title:     String,
    posterUrl: Option[String],
    synopsis:  Option[String],
    genres:    Seq[String],
    runtime:   Option[Int],
    age:       Option[String],
    trailer:   Option[String]
  )

  def parse(html: String, today: LocalDate, cinema: Cinema): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html, RepertoireUrl)
    val blocks   = filmBlocks(document).map(b => keyOf(b.title) -> b).toMap
    val years    = filmwebYears(document)

    SlotsToMovies.fold(scheduleSlots(document, today), _.title, s => Showtime(s.dateTime, None)) { (title, _, showtimes) =>
      val block = blocks.get(keyOf(title))
      CinemaMovie(
        movie      = Movie(
          title          = title,
          runtimeMinutes = block.flatMap(_.runtime),
          releaseYear    = years.get(keyOf(title)),
          genres         = block.map(_.genres).getOrElse(Seq.empty)
        ),
        cinema     = cinema,
        posterUrl  = block.flatMap(_.posterUrl),
        synopsis   = block.flatMap(_.synopsis),
        showtimes  = showtimes,
        trailerUrl = block.flatMap(_.trailer),
        ageRating  = block.flatMap(_.age)
      )
    }
  }

  /** The sidebar schedule: day headers and `HH:MM Title` lines, in order. */
  private def scheduleSlots(document: Document, today: LocalDate): Seq[RawSlot] =
    document.select("aside p").asScala.toSeq.flatMap { p =>
      ScrapeDates.underDayHeaders(ScraperParse.linesOf(p)) {
        case line @ DayHeader(_, _) => ScrapeDates.parseDayMonth(line).flatMap(ScrapeDates.upcomingDate(_, today))
      } {
        case (Screening(time, title), date) => ScrapeClock.parseHHmm(time.nn).map(tm => RawSlot(title.nn.trim, LocalDateTime.of(date, tm))) // `.nn`: the pattern's groups bound here are mandatory
        case _                              => None
      }
    }

  /** Production years from the schedule's Filmweb links, keyed by the film the
   *  link's OWN text names (an empty wrapping link names nothing). */
  private def filmwebYears(document: Document): Map[String, Int] =
    document.select("aside a[href*=filmweb.pl/film/]").asScala.toSeq.flatMap { a =>
      ScraperParse.filmwebSlugYear(a.attr("href")).map(keyOf(a.ownText) -> _)
    }.filter(_._1.nonEmpty).toMap

  /** The post body's film blocks: its Elementor widgets, split at the dividers. */
  private def filmBlocks(document: Document): Seq[FilmBlock] =
    document.select("article .elementor-widget").asScala.toSeq
      .foldLeft(Vector(Vector.empty[Element])) { (groups, widget) =>
        if widget.hasClass("elementor-widget-divider") then groups :+ Vector.empty
        else groups match {
          case earlier :+ current => earlier :+ (current :+ widget)
          case _                  => Vector(Vector(widget)) // the fold starts with one group, so never reached
        }
      }
      .flatMap(blockOf)

  /** One block, or None when it has no title (or no details widget). */
  private def blockOf(widgets: Seq[Element]): Option[FilmBlock] = {
    val (details, titles) = widgets.filter(_.hasClass("elementor-widget-text-editor")).partition(_.text.contains(DetailsMark))
    for
      title   <- titles.map(_.text.trim).find(_.nonEmpty)
      details <- details.headOption
    yield {
      // `<p><strong>LABEL:</strong> value</p>`; the label may be `<b>` and end in a `<br>`.
      val fields = details.select("p").asScala.toSeq.flatMap { p =>
        Option(p.selectFirst("strong, b")).map(_.text.trim.stripSuffix(":").trim.toUpperCase(Locale.ROOT) -> p.ownText.trim)
      }.toMap
      FilmBlock(
        title     = title,
        posterUrl = widgets.filter(_.hasClass("elementor-widget-image"))
                      .flatMap(w => Option(w.selectFirst("img[src]"))).flatMap(ScrapeImages.largestImageUrl).headOption,
        synopsis  = fields.get(SynopsisLabel).filter(_.nonEmpty),
        genres    = fields.get(GenreLabel).toSeq.flatMap(_.split("/")).map(_.trim).filter(_.nonEmpty),
        runtime   = fields.get(RuntimeLabel).flatMap(ScrapeRuntime.runtimeMinutesIn),
        // "b/o" (no restriction) is a marker, not a rating, so only "N+" counts.
        age       = fields.get(AgeLabel).flatMap(AgeYears.findFirstMatchIn).map(m => s"${m.group(1)}+"),
        trailer   = widgets.filter(_.hasClass("elementor-widget-video"))
                      .flatMap(w => YouTubeUrl.findFirstMatchIn(w.attr("data-settings")))
                      .flatMap(m => ScraperParse.canonicalTrailer(m.group(1).nn.replace("\\/", "/"))) // `.nn`: the group is mandatory
                      .headOption
      )
    }
  }

  /** The join key: lower-cased letters and digits only, diacritics kept. */
  private def keyOf(title: String): String =
    Normalizer.normalize(title, Normalizer.Form.NFC).toLowerCase(Locale.ROOT).filter(_.isLetterOrDigit)
}
