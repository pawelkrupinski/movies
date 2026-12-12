package services.cinemas.pl

import java.time.format.DateTimeFormatter
import java.time.{LocalDate, LocalDateTime}
import java.util.Locale


import models.*
import play.api.libs.json.{JsObject, Json}
import services.cinemas.common.ScrapeDates
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.common.{AgeRating, ListingFacts, ListingLedger, ScraperParse, ScrapedSlot, ScrapeHorizon, SingleSiteScraper, SlotsToMovies, ScrapeRuntime}
import services.titles.FormatTags
import tools.{HttpFetch, HttpRead, TimeValue}

/**
 * The cinema run by Janowski Ośrodek Kultury (JOK), Janów Lubelski. It's a
 * WordPress site on "The Events Calendar" plugin, with a dedicated `kino`
 * event category — and, usefully, a JSON REST endpoint for it
 * (`wp-json/tribe/events/v1/events?categories=kino`), so no HTML parsing is
 * needed. One request covers the whole [[ScrapeHorizon.MaxDays]] window, asked from [[KinoJOKClient.RunLookbackDays]]
 * before today: the endpoint's `start_date` keeps only events that START on or after it, so a run that began yesterday
 * would be missing with its remaining days (2026-12-12: every run of the week had started on 12-11, and the venue read
 * nothing). The days before today are then dropped.
 *
 * Each JSON event is a multi-day RUN at one time of day, not one row per
 * showing — `start_date`/`end_date` span the whole run
 * ("2026-10-02 16:00:00" → "2026-10-04 16:00:00" for a film shown at 16:00 on
 * the 2nd, 3rd AND 4th). The showtime detail also lives as loosely-formatted
 * Polish prose inside `description` (day + roman-numeral month, "02 X
 * 16:00"), but every run observed keeps the SAME time of day across its
 * span, so [[ScrapeDates.dailyRange]] — expanding `start_date`'s time across
 * every day up to `end_date`'s date — reads the same showtimes without a
 * roman-numeral parser.
 *
 * Tickets are sold at the door only (the JSON `website` field, where an
 * online ticket link would live, is empty on every event checked), so no
 * booking URL is set.
 */
class KinoJOKClient(
  http:                HttpFetch,
  override val cinema: Cinema    = KinoJOK,
  today:               => LocalDate
) extends SingleSiteScraper {

  protected def siteUrl: String = KinoJOKClient.EventsPageUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] =
    KinoJOKClient.parse(HttpRead.page(http, KinoJOKClient.apiUrl(today.minusDays(KinoJOKClient.RunLookbackDays), today.plusDays(ScrapeHorizon.MaxDays.toLong))), cinema, today)
}

object KinoJOKClient {

  val BaseUrl       = "https://jokjanow.pl"
  val EventsPageUrl = s"$BaseUrl/wydarzenia/kategoria/kino/"

  /** How far before today a run may have begun and still be on: the venue's runs span a weekend (three days), so two
   *  weeks keeps every run seen with room to spare. */
  val RunLookbackDays: Long = 14

  def apiUrl(from: LocalDate, to: LocalDate): String =
    s"$BaseUrl/wp-json/tribe/events/v1/events?start_date=$from&end_date=$to&categories=kino&per_page=100"

  private val DateTimeFmt = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")

  /** The events' showings from `today` on. */
  def parse(json: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    // A body that isn't JSON (a maintenance page, a proxy's HTML) is a failed read and
    // throws; folded into `{}` it read as a venue with nothing on.
    val root   = Json.parse(json)
    val events = (root \ "events").asOpt[Seq[JsObject]].getOrElse(Seq.empty)
    val slots  = events.flatMap(parseEvent).filter(slot => ScrapeHorizon.includes(today)(slot.dateTime.toLocalDate))

    SlotsToMovies.basic(slots, cinema)
  }

  private def parseEvent(ev: JsObject): Seq[ScrapedSlot] = {
    val title = jsonText(ev \ "title")
    val text  = descriptionText(ev)
    val url   = (ev \ "url").asOpt[String].filter(_.nonEmpty)
    val range = for {
      startStr <- (ev \ "start_date").asOpt[String]
      endStr   <- (ev \ "end_date").asOpt[String]
      start    <- TimeValue.of(LocalDateTime.parse(startStr, DateTimeFmt))
      end      <- TimeValue.of(LocalDateTime.parse(endStr, DateTimeFmt))
    } yield ScrapeDates.dailyRange(start.toLocalDate, end.toLocalDate, start.toLocalTime)

    for {
      t   <- title.toSeq
      dts <- range.toSeq
      dt  <- dts
    } yield ScrapedSlot(t, dt, filmUrl = url, posterUrl = (ev \ "image" \ "url").asOpt[String].filter(_.nonEmpty),
                        format = versionOf(text), facts = factsOf(text))
  }

  /** The tribe-events `description` as text: HTML tags dropped, whitespace collapsed. */
  private def descriptionText(ev: JsObject): String =
    jsonText(ev \ "description").map(html => org.jsoup.Jsoup.parse(html).text.replace('\u00a0', ' ')).getOrElse("")

  /** The `(dubbing)` / `(napisy)` note the description prints after the ticket line ("(org.)" is no format). */
  private def versionOf(text: String): List[String] =
    VersionNote.findFirstMatchIn(text).flatMap(m => FormatTags.FormatToken.get(m.group(1).toLowerCase(Locale.ROOT))).toList

  /** The age ("od lat 12"; "b/o" states none) and the facts line "USA 2026 Przygodowy, Animacja. 1 godz. 30 min." */
  private def factsOf(text: String): ListingFacts = {
    val line = FactsLine.findFirstMatchIn(text)
    ListingFacts(
      countries = line.map(m => ScraperParse.listItems(m.group(1))).getOrElse(Seq.empty),
      year      = line.flatMap(_.group(2).toIntOption),
      genres    = line.map(m => ScraperParse.genreNames(ScraperParse.commaItems(m.group(3)))).getOrElse(Seq.empty),
      runtime   = line.flatMap(m => ScrapeRuntime.hoursMinutesRuntime(m.group(4))),
      ageRating = AgeRating.polishMinimumAge(text)
    )
  }

  private val VersionNote = """\((dubbing|napisy|lektor)\)""".r
  private val FactsLine   = """(\p{L}[\p{L} ,/]*?)\s+((?:19|20)\d{2})\s+(.+?)\.\s*(\d+\s*godz\.\s*\d+\s*min)""".r
}
