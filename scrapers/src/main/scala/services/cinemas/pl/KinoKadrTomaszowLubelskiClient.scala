package services.cinemas.pl

import java.nio.charset.StandardCharsets
import java.time.format.DateTimeFormatter
import java.time.{LocalDate, LocalDateTime}
import java.util.Base64

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ChunkedCinemaScraper, DayChunks, ListingLedger, ScrapeClock, ScrapeDates, ScrapeHorizon, ScrapeImages, ScrapeRuntime, ScraperParse, SingleSiteScraper}
import services.titles.FormatTags
import tools.{HttpFetch, HttpRead}

/**
 * Kino KADR (Tomaszowski Dom Kultury, Tomaszów Lubelski) — not to be confused
 * with [[KinoKadrStaszow]], its unrelated Staszów namesake. Its own WordPress
 * site (`kinokadr.pl`) doesn't server-render the schedule: `/repertuar/` ships
 * a 14-day date-picker widget that fetches each day's films from the standard
 * WP AJAX gateway.
 *
 * Two requests per day: a `GET /repertuar/` first, to scrape the current
 * `security` nonce the page's inline script embeds (`data.append("security",
 * "…")`) — then `POST /wp-admin/admin-ajax.php` with
 * `action=kinorep_get_films&date=DD-MM-YYYY&security=<nonce>`, which answers
 * one `article.movie-card` per film screening that day (or a fixed ~200-byte
 * "brak seansów" stub for an empty one). No batch/date-range endpoint exists,
 * so this is [[ChunkedCinemaScraper]]-shaped like [[KinoSwiatowidElblagClient]]
 * — each chunk re-fetches its own nonce (a chunk must stand alone; the nonce
 * isn't shared state across chunk tasks) rather than trusting one scraped at
 * `planChunks` time to still be valid whenever `fetchChunk` runs.
 *
 * Since the 2026-12-20 redesign the site's LiteSpeed cache ships that inline
 * script as a base64 `data:text/javascript` URI, so the script is read from the
 * page's text AND its decoded data scripts. The script now also publishes the
 * days that have films (`krpDatesWithFilms = ["30-12-2026", …]`): the plan is
 * exactly those days, and only a page without that list is walked day by day.
 *
 * Per film:
 *   - `.movie-title`                          → title (an `h3` until the
 *                                                redesign, an `h2` since)
 *   - `.movie-info` first `span`               → "NN min" runtime
 *   - `.movie-extra span.movie-genre`          → comma-list genres
 *   - `.movie-extra span.movie-audio`          → dub/subtitle badge ("Dubbing")
 *   - `.movie-poster img[src]`                 → poster
 *   - `.movie-description .filmPlotsSection__plot` → synopsis (the venue's
 *     template pastes this straight out of Filmweb's own markup)
 *   - `.showtimes .showtime span`              → one `HH:MM` per showing
 *   - `.ticket-container a.trailer-btn[href]`  → YouTube trailer (there is no
 *     ticket-buying link despite the class name — this venue sells at the
 *     door/by phone only)
 *
 * Verified screening real, dated films 2026-09-23 through 2026-10-07 (a small
 * fixed weekly rota, not every day): Mistyczka / 100 dni: Misja Zeus / Lalka,
 * daily at 14:50 / 16:30 / 18:30 on 30 Sep, 1, 3 and 4 Oct 2026.
 */
class KinoKadrTomaszowLubelskiClient(
  http:                HttpFetch,
  override val cinema: Cinema    = KinoKadrTomaszowLubelski,
  today:               => LocalDate
) extends ChunkedCinemaScraper with SingleSiteScraper {

  import KinoKadrTomaszowLubelskiClient.*

  protected def siteUrl: String = RepertoireUrl

  def planChunks()(using ListingLedger): Seq[String] = {
    val script = pageScript()
    val nonce  = nonceIn(script)
    DayChunks.keys(listedDays(script, today).getOrElse(
      ScrapeHorizon.liveDays(today) { day => parseDay(postDay(nonce, day), day, cinema).nonEmpty }))
  }

  def fetchChunk(key: String)(using ListingLedger): Seq[CinemaMovie] = {
    val nonce = nonceIn(pageScript())
    DayChunks.days(key).flatMap(day => parseDay(postDay(nonce, day), day, cinema))
  }

  private def pageScript(): String = withDataScripts(HttpRead.page(http, RepertoireUrl))

  private def postDay(nonce: String, day: LocalDate): String =
    HttpRead.postPage(http, AjaxUrl, s"action=$Action&date=${DateFormat.format(day)}&security=$nonce",
      "application/x-www-form-urlencoded")
}

object KinoKadrTomaszowLubelskiClient {

  val BaseUrl       = "https://kinokadr.pl"
  val RepertoireUrl = s"$BaseUrl/repertuar/"
  val AjaxUrl       = s"$BaseUrl/wp-admin/admin-ajax.php"

  private val Action = "kinorep_get_films"
  private val DateFormat = DateTimeFormatter.ofPattern("dd-MM-yyyy")

  private val NoncePat   = """data\.append\(\s*"security"\s*,\s*"([0-9a-f]+)"\s*\)""".r
  private val DataScript = """data:text/javascript;base64,([A-Za-z0-9+/]+=*)""".r
  private val DayList    = """krpDatesWithFilms\s*=\s*\[([^\]]*)\]""".r
  private val ListedDay  = """"(\d{2})-(\d{2})-(\d{4})"""".r

  /** The page's text followed by every base64 `data:` script it carries, decoded: LiteSpeed moves an inline script
   *  into one. A run whose length no base64 text can have (4n + 1) is not one, and is left out. */
  private def withDataScripts(html: String): String =
    (html +: DataScript.findAllMatchIn(html).map(_.group(1).nn).filter(_.length % 4 != 1).toSeq // `.nn`: the group is mandatory
      .map(encoded => new String(Base64.getDecoder.decode(encoded), StandardCharsets.UTF_8))).mkString("\n")

  private def nonceIn(script: String): String =
    NoncePat.findFirstMatchIn(script).map(_.group(1).nn) // `.nn`: the group is mandatory
      .getOrElse(throw new RuntimeException(s"KinoKadrTomaszowLubelskiClient: no AJAX nonce found on $RepertoireUrl"))

  /** The days the page says have films, from `today` on within the horizon; none when the page publishes no list. */
  private def listedDays(script: String, today: LocalDate): Option[Seq[LocalDate]] =
    DayList.findFirstMatchIn(script).map { list =>
      ListedDay.findAllMatchIn(list.group(1).nn).toSeq // `.nn`: the group is mandatory
        .flatMap(day => ScrapeDates.date(day.group(3).nn.toInt, day.group(2).nn.toInt, day.group(1).nn.toInt)) // `.nn`: the groups read here are mandatory
        .filter(ScrapeHorizon.includes(today)).distinct.sortBy(_.toEpochDay)
    }

  private[cinemas] def parseDay(html: String, day: LocalDate, cinema: Cinema): Seq[CinemaMovie] =
    Jsoup.parse(html, BaseUrl).select("article.movie-card").asScala.toSeq.flatMap(parseFilm(_, day, cinema))

  private def parseFilm(article: Element, day: LocalDate, cinema: Cinema): Option[CinemaMovie] = {
    val format = Option(article.selectFirst(".movie-extra span.movie-audio")).map(_.text).toSeq
      .flatMap(FormatTags.formatTokensIn).distinct.toList

    val showtimes = article.select(".showtimes .showtime span").asScala.toSeq
      .flatMap(s => ScrapeClock.parseHHmm(s.text))
      .map(t => Showtime(LocalDateTime.of(day, t), None, format = format))

    for
      title <- Option(article.selectFirst(".movie-title")).map(_.text.trim).filter(_.nonEmpty)
      if showtimes.nonEmpty
    yield CinemaMovie(
      movie     = Movie(
        title,
        runtimeMinutes = Option(article.selectFirst(".movie-info span")).map(_.text)
                            .flatMap(ScrapeRuntime.runtimeMinutesIn),
        genres         = Option(article.selectFirst(".movie-extra span.movie-genre")).map(_.text).toSeq
                            .flatMap(ScraperParse.commaItems)
      ),
      cinema      = cinema,
      posterUrl   = Option(article.selectFirst(".movie-poster img[src]")).flatMap(ScrapeImages.largestImageUrl),
      ageRating   = Option(article.selectFirst(".movie-age")).map(_.text.trim).filter(_.nonEmpty),
      synopsis    = Option(article.selectFirst(".movie-description .filmPlotsSection__plot")).map(_.text.trim).filter(_.nonEmpty),
      showtimes   = showtimes.sortBy(_.dateTime),
      trailerUrl  = Option(article.selectFirst(".ticket-container a.trailer-btn[href]")).map(_.attr("abs:href"))
                      .filter(_.nonEmpty).flatMap(ScraperParse.canonicalTrailer)
    )
  }
}
