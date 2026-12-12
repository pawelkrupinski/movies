package services.cinemas.pl

import java.time.LocalDate
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{ScrapeClock, ScrapeDates, ScraperParse, ScrapeRuntime}
import services.cinemas.common.{AgeRating, ListingFacts, ListingPageScraper, ScrapedSlot, SlotsToMovies}
import services.titles.FormatTags
import tools.HttpFetch

/**
 * Kinoteatr Zbyszek (Dzierżoniowski Ośrodek Kultury, Dzierżoniów). Its
 * repertoire at `dok.pl/kino` is a server-rendered Drupal calendar block
 * (`#block-calendarblock`): one `div.day` per calendar day carrying the date
 * on its cell anchor (`a[data-date]`, e.g. "26 Czerwiec 2026" — a Polish
 * *nominative* month name, with the year, so no inference), and a
 * `ul.events-bubble` of `li.event` rows, one per screening. Each event row is
 * self-contained in `data-*`:
 *   - `data-title`      → film title (ALL-CAPS — sentence-cased here)
 *   - `data-hours`      → the single screening time ("16:00")
 *   - `data-ticket`     → biletyna booking link (tickets are still sold there;
 *                          only the SCHEDULE moved off biletyna onto dok.pl)
 *   - `data-link`       → the dok.pl film page, reused as the film URL
 *   - `data-poster`     → poster image
 *   - `data-soundtrack` → "dubbing"/"napisy"/"oryginalny", surfaced as the
 *                          screening's `format` badge (DUB/NAP)
 *
 * There is no JSON-LD. Previously scraped via biletyna.pl, which no longer
 * carries the film repertoire for this venue.
 *
 * The calendar also lists a "KINO NIECZYNNE" (cinema-closed) placeholder on
 * dark days — a `data-hours="00:00"` row with no ticket/genre — which is not a
 * film and is dropped here. No live stage/music events appear in the feed (all
 * `data-genre`s are film genres), so `OnlyMovieEventsFilter` isn't needed.
 */
class KinoZbyszekClient(http: HttpFetch, override val cinema: Cinema = KinoZbyszek)
    extends ListingPageScraper(http, KinoZbyszekClient.RepertoireUrl, KinoZbyszekClient.RepertoireUrl) {
  protected def parsePage(html: String): Seq[CinemaMovie] =
    KinoZbyszekClient.parse(html, cinema)
}

object KinoZbyszekClient {

  val BaseUrl       = "https://dok.pl"
  val RepertoireUrl = s"$BaseUrl/kino"

  // The day-cell anchor carries the date as "26 Czerwiec 2026" — day, Polish
  // NOMINATIVE month name (capitalised), year.

  def parse(html: String, cinema: Cinema): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html, BaseUrl)

    val slots = document.select("#block-calendarblock div.day").asScala.toSeq.flatMap { day =>
      parseDate(day).toSeq.flatMap(date => day.select("li.event").asScala.toSeq.flatMap(parseEvent(_, date)))
    }

    SlotsToMovies.basic(slots, cinema)
  }

  // The day's date from the cell anchor's `data-date`.
  private def parseDate(day: Element): Option[LocalDate] =
    Option(day.selectFirst("a[data-date]")).map(_.attr("data-date")).flatMap(ScrapeDates.parseDayMonthYear)

  private def parseEvent(ev: Element, date: LocalDate): Option[ScrapedSlot] = {
    val rawTitle = ev.attr("data-title").trim
    // "KINO NIECZYNNE" is the cinema-closed placeholder (always `data-hours=00:00`,
    // no ticket); it isn't a film, so drop it.
    if (rawTitle.isEmpty || rawTitle.equalsIgnoreCase("KINO NIECZYNNE")) None
    else
      for {
        time <- ScrapeClock.parseHHmm(ev.attr("data-hours"))
      } yield ScrapedSlot(
        title      = ScraperParse.sentenceCase(rawTitle),
        dateTime   = date.atTime(time),
        bookingUrl = Some(ev.attr("data-ticket").trim).filter(_.nonEmpty),
        filmUrl    = Some(ev.attr("abs:data-link")).filter(_.nonEmpty),
        posterUrl  = Some(ev.attr("data-poster").trim).filter(_.nonEmpty),
        format     = FormatTags.FormatToken.get(ev.attr("data-soundtrack").trim.toLowerCase(Locale.ROOT)).toList,
        facts      = ListingFacts(
          countries = ScraperParse.commaItems(ev.attr("data-production")),
          runtime   = ScrapeRuntime.hoursMinutesRuntime(ev.attr("data-duration")),
          genres    = ScraperParse.commaItems(ev.attr("data-genre")),
          ageRating = AgeRating.normalize(ev.attr("data-age")))
      )
  }
}
