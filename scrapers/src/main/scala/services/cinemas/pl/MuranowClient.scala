package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import services.titles.FormatTags
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse, ScrapeRuntime}
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.{SingleSiteScraper, PageDetails, FilmDetail}
import tools.{HttpFetch, HttpRead}

/**
 * Kino Muranów (Warszawa, Gutek Film). The repertoire page is a month
 * calendar: each filled day column holds the day's screenings, each with its
 * time, title, ticket link (`/tickets/<id>/buy`) and a link to the film's
 * Drupal node (`/film/<slug>`) carrying the richer metadata. Films are grouped
 * by that slug; the per-film detail page is fetched for runtime / director /
 * year / countries / genres / synopsis, degrading to listing-only on failure.
 */
class MuranowClient(protected val http: HttpFetch, today: => LocalDate
) extends SingleSiteScraper with PageDetails {

  val cinema: Cinema = KinoMuranow

  import MuranowClient.{BaseUrl, RepertoireUrl}

  protected def siteUrl: String = BaseUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = MuranowClient.repertoire(Jsoup.parse(HttpRead.page(http, RepertoireUrl)), today, cinema)

  override val detailGroup: String = "muranow"

  /** Deferred per-film detail fetch — the EnrichDetails task calls this with the
   *  movie's filmUrl (e.g. `https://kinomuranow.pl/film/<slug>`). None on fetch
   *  failure so the task stays stale and is retried rather than recording an
   *  empty result as fresh.
   */
  protected def detailParser: String => FilmDetail = MuranowClient.parseDetail
}

object MuranowClient {

  private val BaseUrl       = "https://kinomuranow.pl"
  private val RepertoireUrl = s"$BaseUrl/repertuar/"

  private case class RawSlot(slug: String, title: String, dateTime: LocalDateTime, poster: Option[String], bookingUrl: Option[String])

  /** The repertoire page's films, its month label's year placed against `today`'s. */
  def repertoire(document: Document, today: LocalDate, cinema: Cinema): Seq[CinemaMovie] = {
    val year = yearFromLabel(Option(document.selectFirst("p.calendar-seance-full__month-label")).map(_.text).getOrElse(""), today.getYear)

    val slots = document.select("div.calendar-seance-full__day--filled").asScala.toSeq.flatMap { day =>
      dayDate(day, year) match {
        case None => Seq.empty[RawSlot]
        case Some(date) =>
          day.select("div.movie-calendar-info").asScala.toSeq.flatMap { info =>
            for
              _     <- Option(info.selectFirst("div.movie-calendar-info__inner"))  // only a slot with an inner block
              time  <- Option(info.selectFirst("span.movie-calendar-info__date")).map(_.text.trim)
              dt    <- parseTime(date, time)
              title <- Option(info.selectFirst("h5.movie-calendar-info__title")).map(_.text.trim).filter(_.nonEmpty)
            yield {
              val expand  = Option(info.selectFirst("div.movie-calendar-info-expand"))
              val thumb   = expand.flatMap(e => Option(e.selectFirst("a.movie-calendar-info-expand__thumb")))
              val slug    = thumb.map(_.attr("href")).flatMap(slugOf).getOrElse(title)
              val poster  = thumb.flatMap(t => Option(t.selectFirst("img[src]"))).flatMap(ScrapeImages.largestImageSource)
              val booking = expand.flatMap(e => Option(e.selectFirst("a[href][class*=c-button-tickets--buy-link]")))
                              .map(_.attr("href")).filter(_.nonEmpty).map(ScraperParse.onSite(BaseUrl))
              RawSlot(slug, title, dt, poster, booking)
            }
          }
      }
    }

    SlotsToMovies.fold(slots, _.slug, s => Showtime(s.dateTime, s.bookingUrl, None, Nil), order = SlotsToMovies.MovieOrder.asGrouped) { (slug, group, showtimes) =>
      val primary = group.first
      CinemaMovie(
        movie      = Movie(title = primary.title),
        cinema     = cinema,
        posterUrl  = group.flatMap(_.poster).headOption,
        filmUrl    = if slug.startsWith("/") then Some(BaseUrl + slug) else None,
        showtimes  = showtimes,
        trailerUrl = None
      )
    }
  }

  private val YearPat = """\b(20\d{2})\b""".r

  /** A credits-only body line, e.g. "Przechodzień Passer-By reż. Andrzej
   *  Titkow, Polska, 1984, 36 min" — director + country + year + runtime, no
   *  prose. Used to skip such lines when picking the synopsis paragraph. */
  private[cinemas] val CreditsLine = """(?i)\breż\.\s.*,\s*\d{4},\s*\d+\s*min\s*$""".r

  def yearFromLabel(label: String, fallbackYear: Int): Int =
    YearPat.findFirstMatchIn(label).map(_.group(1).nn.toInt).getOrElse(fallbackYear) // `.nn`: the group is mandatory

  def slugOf(href: String): Option[String] =
    """(/film/[^?#"']+)""".r.findFirstMatchIn(href).map(_.group(1).nn) // `.nn`: the group is mandatory

  /** Build the cell's date from its day-number + Polish month name, taking the
   *  year from the calendar header but rolling forward when the cell's month is
   *  earlier than the header's (a December→January calendar wrap). */
  def dayDate(day: Element, headerYear: Int): Option[java.time.LocalDate] =
    for
      dStr  <- Option(day.selectFirst("span.cell-date-header__day-num")).map(_.text.trim)
      mName <- Option(day.selectFirst("span.cell-date-header__day-month")).map(_.text.trim.toLowerCase(Locale.ROOT))
      d     <- dStr.toIntOption
      m     <- ScrapeDates.polishMonth(mName)
    yield java.time.LocalDate.of(headerYear, m, d)

  def parseTime(date: java.time.LocalDate, time: String): Option[LocalDateTime] =
    ScrapeClock.atClock(date, time)

  /** One running time per film the screening shows, "+"-joined: "36 min + 93 min" (a short before a feature). */
  private val FilmRuntimes = """\d+\s*min\.?(?:\s*\+\s*\d+\s*min\.?)+""".r
  private val Minutes      = """\d+""".r

  /** How long the screening runs: "97 min"; a relay's "około 2 godzin i 50 minut, w tym jedna przerwa", its hours
   *  counted too; a bill of several films' "36 min + 93 min" (the 100th Konwicki anniversary's "Przechodzień" and "Jak
   *  daleko stąd, jak blisko"), their sum: the bill is neither film, and its first film's 36 minutes read as the whole
   *  screening's made a fact for the short alone. */
  private[cinemas] def screeningRuntime(duration: String): Option[Int] = duration.trim match {
    case FilmRuntimes() => Some(Minutes.findAllIn(duration).map(_.toInt).sum).filter(_ > 0)
    case _              => ScrapeRuntime.hoursMinutesRuntime(duration)
  }

  private def field(document: org.jsoup.nodes.Document, name: String): Option[String] =
    Option(document.selectFirst(s"div.field--name-$name .field__item")).map(_.text.trim).filter(_.nonEmpty)

  private def fields(document: org.jsoup.nodes.Document, name: String): Seq[String] =
    document.select(s"div.field--name-$name .field__item").asScala.toSeq.map(_.text.trim).filter(_.nonEmpty)

  /** Parse the Drupal `/film/<slug>` node for the metadata fields. */
  def parseDetail(html: String): FilmDetail = {
    val document = Jsoup.parse(html)
    FilmDetail(
      runtimeMinutes = field(document, "field-movie-duration").flatMap(screeningRuntime),
      releaseYear    = field(document, "field-movie-production-year").flatMap(s => """(\d{4})""".r.findFirstMatchIn(s).map(_.group(1).nn.toInt)), // `.nn`: the group is mandatory
      countries      = fields(document, "field-movie-production-country"),
      genres         = field(document, "field-movie-category").toSeq.flatMap(ScraperParse.commaItems)
                         .map(tools.TextNormalization.titleCaseIfAllLower),
      director       = field(document, "field-movie-director").toSeq.flatMap(ScraperParse.commaItems),
      cast           = field(document, "field-movie-cast").toSeq.flatMap(ScraperParse.commaItems),
      originalTitle  = field(document, "field-movie-original-title"),
      // Retrospective screenings lead the body with a credits-only paragraph
      // ("<title> <orig> reż. <dir>, <country>, <year>, <NN> min") before the
      // real prose. Take the first body paragraph that ISN'T such a line.
      synopsis       = document.select("div.field--name-body p").asScala.toSeq.map(_.text.trim)
                         .filter(_.length > 20).find(MuranowClient.CreditsLine.findFirstIn(_).isEmpty),
      // The Drupal remote-video paragraph renders the trailer as
      // `<div class="youtube-player" data-vid="<id>">`; build the canonical
      // watch URL from the id.
      trailerUrl     = Option(document.selectFirst("div.youtube-player[data-vid]")).map(_.attr("data-vid")).filter(_.nonEmpty)
                         .flatMap(id => ScraperParse.canonicalTrailer(s"https://www.youtube.com/watch?v=$id")),
      // "16+" ("bez ograniczeń wiekowych" states no age)
      ageRating      = field(document, "field-movie-age-category").filter(_.matches("""\d{1,2}\+""")),
      // "francuski - napisy polskie" / "polski dubbing": the version the film is shown in
      format         = field(document, "field-movie-language").toList
                         .flatMap(language => FormatTags.formatTokensIn(language.toLowerCase(java.util.Locale.ROOT))).distinct
    )
  }
}
