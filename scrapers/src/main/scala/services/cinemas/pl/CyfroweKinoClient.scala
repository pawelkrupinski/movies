package services.cinemas.pl

import java.time.LocalDateTime

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ListingPageScraper, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse, ScrapeRuntime}
import services.titles.rules.TitleRuleKey
import services.titles.FormatTags
import services.titles.TitleNormalizer
import tools.HttpFetch

/**
 * Cyfrowe Kino (Środa Śląska, run by the Dom Kultury). Its listing at
 * `dksrodaslaska.pl/aktualny-repertuar/` is a server-rendered WordPress
 * "amy-movie" theme page — one `div.amy-movie-item` per film:
 *   - `h3.amy-movie-field-title a` → title, but DIRTY: often wrapped as
 *     "DD.MM / DKF TITLE / napisy" (leading short date, a "DKF" tag, a trailing
 *     version/age tag). `cleanTitle` strips the noise segments.
 *   - `.entry-showtime .st-item` → one block per screening DATE; `.st-title
 *     label` is `DD/MM/YYYY` (year present, no inference) and `ul li` holds that
 *     date's times ("19:00", sometimes "17:00 NAPISY").
 *   - `.amy-movie-item-poster img[data-src]` → poster (the `src` is a lazyload
 *     SVG placeholder).
 * The only booking link is a single static URL, useless as a per-screening id,
 * so showtimes carry no booking.
 *
 * Previously scraped from Filmweb, which had silently gone empty for the venue
 * (every poll returned `[]`) though the cinema is open and screening.
 */
class CyfroweKinoClient(http: HttpFetch, override val cinema: Cinema = KinoCyfroweKino,
                        titles: TitleNormalizer)
    extends ListingPageScraper(http, CyfroweKinoClient.RepertoireUrl, CyfroweKinoClient.BaseUrl) {
  protected def parsePage(html: String): Seq[CinemaMovie] =
    CyfroweKinoClient.parse(html, cinema, titles)
}

object CyfroweKinoClient {

  val BaseUrl       = "https://dksrodaslaska.pl"
  val RepertoireUrl = s"$BaseUrl/aktualny-repertuar/"

  private val ShortDate = """^\d{1,2}\.\d{1,2}$""".r            // "15.06" noise segment
  // Segments that are version / age-rating metadata, not part of the title.
  private val NoiseSeg  = """(?i)^(napisy|dubbing|dubbing i napisy|napisy i dubbing|lektor|2D|3D|od\s+lat\s+\d+|od\s+\d+\s+lat|b/o|\d+\+)$""".r

  def parse(html: String, cinema: Cinema, titles: TitleNormalizer): Seq[CinemaMovie] =
    Jsoup.parse(html, BaseUrl).select("div.amy-movie-item").asScala.toSeq.flatMap(parseMovie(_, cinema, titles))

  private def parseMovie(item: Element, cinema: Cinema, titles: TitleNormalizer): Option[CinemaMovie] =
    for {
      rawTitle <- Option(item.selectFirst("h3.amy-movie-field-title a")).map(_.text)
      title     = titles.cinemaClean(TitleRuleKey("cyfrowe-kino"), cleanTitle(rawTitle)) if title.nonEmpty
      showtimes = parseShowtimes(item).map(_.copy(format = versionOf(rawTitle)))
      if showtimes.nonEmpty
    } yield CinemaMovie(
      movie     = Movie(title, runtimeMinutes = Option(item.selectFirst(".amy-movie-field-duration")).flatMap(el => ScrapeRuntime.hoursMinutesRuntime(el.text))),
      cinema    = cinema,
      posterUrl = Option(item.selectFirst(".amy-movie-item-poster img"))
                    .flatMap(img => if (img.hasAttr("data-src")) ScrapeImages.imageUrl(img, "data-src") else ScrapeImages.largestImageUrl(img)),
      filmUrl   = Option(item.selectFirst("h3.amy-movie-field-title a")).map(_.absUrl("href")).filter(_.nonEmpty),
      showtimes = showtimes
    )

  /** Each `.st-item` is one date (`DD/MM/YYYY`) holding its own `ul li` times. */
  private def parseShowtimes(item: Element): Seq[Showtime] =
    item.select(".entry-showtime .st-item").asScala.toSeq.flatMap { st =>
      val date = Option(st.selectFirst(".st-title label")).map(_.text.trim)
        .flatMap(ScrapeDates.parseDate)
      date.toSeq.flatMap { d =>
        st.select("ul li").asScala.toSeq.flatMap { li =>
          ScrapeClock.parseHHmm(li.text).map(t => Showtime(LocalDateTime.of(d, t), None))
        }
      }
    }.distinctBy(_.dateTime).sortBy(_.dateTime)

  /** The version segments `cleanTitle` drops on its way to the title — the
   *  `napisy` in "15.06 / DKF WERDYKT / napisy" — read as what they are. They are
   *  matched by the same [[NoiseSeg]] pattern for the same reason (a whole
   *  slash-segment naming a version), so the two readings cannot drift apart:
   *  what one removes from the title, the other keeps as the badge. An age
   *  segment ("od lat 12") names no version and yields nothing.
   *
   *  Public — unlike its `cleanTitle` sibling — so a spec can feed it the age
   *  segment the recorded fixture does not happen to contain. */
  def versionOf(raw: String): List[String] =
    raw.split("/").map(_.trim).filter(s => NoiseSeg.findFirstMatchIn(s).isDefined)
      .flatMap(FormatTags.formatTokensIn).distinct.toList

  /** "15.06 / DKF WERDYKT / napisy" → "Werdykt". Split on `/`, drop the
   *  short-date and version/age segments, take the longest remaining segment as
   *  the title (stripping a leading "DKF " tag), then sentence-case it. */
  private[cinemas] def cleanTitle(raw: String): String = {
    val kept = raw.split("/").map(_.trim).filter(_.nonEmpty)
      .filterNot(s => ShortDate.findFirstMatchIn(s).isDefined)
      .filterNot(s => NoiseSeg.findFirstMatchIn(s).isDefined)
    val title = kept.sortBy(-_.length).headOption.getOrElse("")
      .replaceFirst("""(?i)^DKF\s+""", "").trim
    ScraperParse.sentenceCase(title)
  }
}
