package services.cinemas.pl

import java.time.LocalDateTime

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ScrapeClock, ScrapeDates, ScrapeImages, ScrapeRuntime}
import services.cinemas.common.SynopsisProse
import services.cinemas.common.{ListingPageScraper, SlotsToMovies}
import tools.HttpFetch

/**
 * Kino Scena Kultura (Knurów). Its repertoire at
 * `www.kinoscenakultura.pl/repertuar` is a server-rendered page — one
 * `div.col-md-6.col-lg-4` block per screening, grouped under day headers. Each
 * block carries everything we need:
 *   - `h3 > a[href^=/repertuar/]` → the film title (link text), whose `href`
 *     ends in a `/YYYY-MM-DD-HH-mm` path segment encoding the LOCAL screening
 *     date+time directly (no timezone math — the day header and the
 *     `event-date` span both confirm the same instant, so the path is the
 *     single source of truth).
 *   - `div.event-attribute` → "Genre, Genre | 12+ | 124 min." — genres are the
 *     comma-list before the first `|`.
 *   - `div.event-img img` → poster.
 *   - `div.event-desc` → synopsis.
 *
 * Tickets are sold via biletyna.pl, but biletyna's events array is currently
 * empty for this venue, so we scrape the cinema's OWN site. The `buy-btn` link
 * is a per-screening biletyna anchor whose `href` is an ISO UTC instant rather
 * than a real booking URL, so no booking link is surfaced.
 */
class KinoScenaKulturaClient(
  http:        HttpFetch,
  override val cinema: Cinema = KinoScenaKultura
) extends ListingPageScraper(http, KinoScenaKulturaClient.RepertoireUrl, KinoScenaKulturaClient.RepertoireUrl) {
  protected def parsePage(html: String): Seq[CinemaMovie] =
    KinoScenaKulturaClient.parse(html, cinema)
}

object KinoScenaKulturaClient {

  val BaseUrl       = "https://www.kinoscenakultura.pl"
  val RepertoireUrl = s"$BaseUrl/repertuar"

  /** The `/YYYY-MM-DD-HH-mm` tail of a screening's `/repertuar/<slug>/…` link. */
  private val DateTimePat = """/(\d{4})-(\d{2})-(\d{2})-(\d{2})-(\d{2})$""".r


  private case class RawSlot(
    title:     String,
    dateTime:  LocalDateTime,
    posterUrl: Option[String],
    synopsis:  Option[String],
    genres:    Seq[String],
    runtime:   Option[Int],
    ageRating: Option[String]
  )

  def parse(html: String, cinema: Cinema): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html, BaseUrl)
    val slots    = document.select("div.col-md-6.col-lg-4").asScala.toSeq.flatMap(parseBlock)

    SlotsToMovies.fold(
      slots,
      keyOf      = _.title,
      showtimeOf = s => Showtime(s.dateTime, None),
      distinctBy = SlotsToMovies.byTime
    ) { (title, group, showtimes) =>
      CinemaMovie(
        movie     = Movie(title, runtimeMinutes = group.flatMap(_.runtime).headOption,
                          genres = group.flatMap(_.genres).distinct),
        cinema    = cinema,
        posterUrl = group.flatMap(_.posterUrl).headOption,
        ageRating = group.flatMap(_.ageRating).headOption,
        synopsis  = group.flatMap(_.synopsis).headOption,
        showtimes = showtimes
      )
    }
  }

  private def parseBlock(block: Element): Option[RawSlot] =
    for
      link  <- Option(block.selectFirst("h3 a[href*=/repertuar/]"))
      title  = link.text.trim if title.nonEmpty
      dt    <- DateTimePat.findFirstMatchIn(link.attr("href")).flatMap(dateTimeOf)
    yield RawSlot(
      title     = title,
      dateTime  = dt,
      posterUrl = Option(block.selectFirst("div.event-img img")).flatMap(ScrapeImages.largestImageUrl),
      synopsis  = Option(block.selectFirst("div.event-desc")).map(SynopsisProse.blockText(_).trim).filter(_.length > 20),
      genres    = genresOf(block),
      runtime   = runtimeOf(block),
      ageRating = ageOf(block)
    )

  /** The local `LocalDateTime` from a `(yyyy, MM, dd, HH, mm)` match. */
  private def dateTimeOf(m: scala.util.matching.Regex.Match): Option[LocalDateTime] =
    for
      date <- ScrapeDates.date(m.group(1).nn.toInt, m.group(2).nn.toInt, m.group(3).nn.toInt) // `.nn`: the groups read here are mandatory
      time <- ScrapeClock.clockAt(m, 4)
    yield LocalDateTime.of(date, time)

  /** Genres are the comma-list before the first `|` in the
   *  "Thriller, Sci-Fi | 12+ | 124 min." attribute line. */
  private def genresOf(block: Element): Seq[String] =
    Option(block.selectFirst("div.event-attribute")).map(_.text).toSeq
      .flatMap(_.split("\\|").headOption)
      .flatMap(_.split(",").map(_.trim))
      .filter(_.nonEmpty)

  private val AgeBadge = """^\d{1,2}\+$""".r

  /** The "12+" segment of the attribute line ("Thriller, Sci-Fi | 12+ | 124 min."). */
  private def ageOf(block: Element): Option[String] =
    Option(block.selectFirst("div.event-attribute")).map(_.text).toSeq
      .flatMap(_.split("\\|")).map(_.trim).find(AgeBadge.matches)

  /** Runtime in minutes from the "… | 124 min." tail of the attribute line. */
  private def runtimeOf(block: Element): Option[Int] =
    Option(block.selectFirst("div.event-attribute")).map(_.text)
      .flatMap(ScrapeRuntime.runtimeMinutesIn)
}
