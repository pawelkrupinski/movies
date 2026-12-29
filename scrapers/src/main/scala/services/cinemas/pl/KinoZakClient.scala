package services.cinemas.pl

import java.time.{LocalDate, LocalDateTime, LocalTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.SingleSiteScraper
import services.cinemas.common.{ListingLedger, ListingPages, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse}
import tools.{HttpFetch, HttpRead}
import tools.RegexText.rx

/**
 * Kino Żak — the film screen of Klub Żak in Gdańsk (Trójmiasto). The site
 * (klubzak.com.pl, a bespoke CMS) server-renders a calendar at
 * `/pl/kalendarz?category=kino` filtered to film events; each event is a
 * `<a class="box" href="/pl/kalendarz/<slug>~zNNN">` card carrying the title,
 * a poster, and a `date-info` heading.
 *
 * Two screening shapes share that card:
 *   - Single screenings render a concrete `<span class="hour">HH:MM</span>`
 *     plus one `<span class="day">` and an abbreviated month (`Cze`, `Lip`).
 *     That's the whole schedule — no detail fetch needed.
 *   - Multi-day runs render "Od DD Mon Do DD Mon" with NO hour. The listing
 *     can't say when each day's screening starts (and a run can mix times,
 *     e.g. "5-7 czerwca o 18:00 / 8-9 czerwca o 20:00"), so for those we fetch
 *     the event's detail page and read its `<h3>Seans(e)</h3>` block — the
 *     authoritative schedule, in full genitive month names (`PolishMonths`).
 *
 * The calendar carries no year (only day + month); `today` anchors year
 * inference (roll a past month forward to next year). Production passes the
 * real Warsaw date; fixture-replay tests pin it to the capture date.
 */
class KinoZakClient(http: HttpFetch, override val cinema: Cinema,
                    today: => LocalDate)
    extends SingleSiteScraper {

  import KinoZakClient.*

  /** What a detail page contributes: the authoritative Seans schedule plus the
   *  director(s) and production year read off the `reż. …` credits line. */
  private case class Detail(seans: Seq[Segment], director: Seq[String], year: Option[Int], cast: Seq[String], runtime: Option[Int])
  private object Detail { val empty = Detail(Seq.empty, Seq.empty, None, Seq.empty, None) }

  protected def siteUrl: String = ListingUrl

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val cards = parseListing(HttpRead.page(http, ListingUrl))

    // Multi-day cards have no listing hour — fetch their detail pages and read
    // the Seans block for the real times. Single cards are already complete.
    // The same detail HTML also carries the `reż. …` credits line, so we read
    // the director and production year out of it in that one fetch.
    val detailUrls  = cards.filter(_.listingTimes.isEmpty).map(_.detailUrl).distinct
    val detailByUrl = ListingPages.readMore("kino-zak-details", detailUrls, identity, timeout = ListingPages.SlowPageTimeout) { url =>
      Option(HttpRead.page(http, url)).map(parseDetail).getOrElse(Detail.empty)
    }.toMap
    movies(cards, detailByUrl, today)
  }

  /** The listing's films: each card's showtimes -- its own listing hours, else its detail page's Seans block -- with
   *  the detail page's director and year; a card with no showtime left out. */
  private def movies(cards: Seq[Card], detailByUrl: Map[String, Detail], day: LocalDate): Seq[CinemaMovie] =
    cards.flatMap { c =>
      val detail = detailByUrl.getOrElse(c.detailUrl, Detail.empty)
      val showtimes =
        if c.listingTimes.nonEmpty then
          c.listingTimes.flatMap(t => slotsFor(Seq(c.day -> c.month), t, day))
        else
          detail.seans.flatMap(seg => slotsFor(seg.days.map(d => d -> seg.month), seg.time, day))

      val sorted = showtimes
        .map(dt => Showtime(dt, Some(c.detailUrl)))
        .distinctBy(s => (s.dateTime, s.bookingUrl))
        .sortBy(_.dateTime)

      Option.when(sorted.nonEmpty)(CinemaMovie(
        movie     = Movie(c.title, runtimeMinutes = detail.runtime, releaseYear = detail.year),
        cinema    = cinema,
        posterUrl = c.poster,
        filmUrl   = Some(c.detailUrl),
        director  = detail.director,
        cast      = detail.cast,
        showtimes = sorted
      ))
    }.sortBy(_.movie.title)

  /** Resolve (day, month) pairs at one time into `LocalDateTime`s, inferring
   *  the year from `day`, today. */
  private def slotsFor(days: Seq[(Int, Int)], time: LocalTime, day: LocalDate): Seq[LocalDateTime] =
    days.flatMap { case (dayOfMonth, month) =>
      ScrapeDates.monthDay(dayOfMonth, month).flatMap(ScrapeDates.upcomingMonthDate(_, day)).map(LocalDateTime.of(_, time))
    }

  // ── Listing ─────────────────────────────────────────────────────────────

  /** One film card off the calendar listing. `listingTimes` is non-empty only
   *  for single screenings (the listing's `<span class="hour">`); multi-day
   *  runs leave it empty and are resolved from the detail page. */
  private case class Card(detailUrl: String, title: String, poster: Option[String],
                          day: Int, month: Int, listingTimes: Seq[LocalTime])

  private def parseListing(html: String): Seq[Card] =
    Jsoup.parse(html).select("a.box[href*=~z]").asScala.toSeq.flatMap { box =>
      val href  = box.attr("href")
      val title = Option(box.selectFirst("h2")).map(_.text.trim).filter(_.nonEmpty)
      val days  = box.select("span.day").asScala.toSeq.flatMap(d => d.text.trim.toIntOption)
      // Month tokens excluding the "Od"/"Do" range labels (which use the same
      // `span.month` class). Take the first — single cards have one month, and
      // multi-day cards resolve their real month off the detail page anyway.
      val months = box.select("span.month").asScala.toSeq.map(_.text.trim)
        .flatMap(MonthAbbrev.get)
      val hours  = box.select("span.hour").asScala.toSeq
        .flatMap(h => ScrapeClock.parseHHmm(h.text.trim))
      val poster = Option(box.selectFirst("div.img img[src]")).flatMap(ScrapeImages.largestImageSource)
        .map(absolute)
      for
        t <- title
        d <- days.headOption
        m <- months.headOption
      yield Card(absolute(href), t, poster, d, m, hours)
    }

  // ── Detail page (Seans block + credits) ────────────────────────────────────

  /** One schedule line off a detail page: a day (or day-range) at one time.
   *  e.g. "5-7 czerwca o 18:00" → Segment(Seq(5,6,7), 6, 18:00). */
  private case class Segment(days: Seq[Int], month: Int, time: LocalTime)

  private def parseDetail(html: String): Detail = {
    val document = Jsoup.parse(html)
    val block = document.select("h3").asScala
      .find(h => SeansHeading.contains(h.text.trim))
      .flatMap(h => Option(h.parent))
    val seans = block.toSeq.flatMap { element =>
      // The block holds one or more lines separated by <br>; jsoup's
      // wholeText keeps the line breaks the <br>s introduce.
      element.wholeText.split("\n").map(_.trim).filter(_.nonEmpty).toSeq.flatMap(parseSeansLine)
    }
    // `text()` decodes the `&nbsp;` after "reż." to a plain space, so the
    // credits parser sees "reż. <name>" regardless of the source entity.
    val (director, year) = parseCredits(document.text())
    val credits = document.text()
    Detail(seans, director, year, parseCast(credits), parseRuntime(credits))
  }

  /** "13 – 16 lipca o 17:45" / "24 lipca o 20:00" → a Segment, or None. */
  private def parseSeansLine(line: String): Option[Segment] =
    SeansLine.findFirstMatchIn(line).flatMap { m =>
      val from  = m.group(1).nn.toInt // `.nn`: the group is mandatory
      val to    = Option(m.group(2)).map(_.toInt).getOrElse(from)
      val month = ScrapeDates.PolishMonths.get(m.group(3).nn.toLowerCase(Locale.ROOT)) // `.nn`: the group is mandatory
      val time  = ScrapeClock.parseHHmm(m.group(4).nn) // `.nn`: the group is mandatory
      for  mo <- month; t <- time if to >= from 
        yield Segment((from to to).toSeq, mo, t)
    }
}

object KinoZakClient {
  val ListingUrl = "https://klubzak.com.pl/pl/kalendarz?category=kino"

  private val SeansHeading = Set("Seans", "Seanse")

  /** "DD[ - DD] <month-genitive> o HH:MM" — the day-range separator is a hyphen
   *  or an en/em-dash with optional surrounding spaces. */
  private val SeansLine =
    rx"""(\d{1,2})(?:\s*[-–—]\s*(\d{1,2}))?\s+([\p{L}]+)\s+o\s+(${ScrapeClock.ClockText})"""

  /** Polish month abbreviations as the calendar listing spells them
   *  (`Cze`, `Lip`, …) → month number. */
  val MonthAbbrev: Map[String, Int] = Map(
    "Sty" -> 1, "Lut" -> 2, "Mar" -> 3, "Kwi" -> 4, "Maj" -> 5, "Cze" -> 6,
    "Lip" -> 7, "Sie" -> 8, "Wrz" -> 9, "Paź" -> 10, "Lis" -> 11, "Gru" -> 12
  )

  private def absolute(url: String): String =
    if url.startsWith("http") then url
    else "https://klubzak.com.pl" + (if url.startsWith("/") then url else "/" + url)

  /** Director(s) after the literal "reż.", up to the first en-dash, spaced hyphen, comma, or
   *  the literal "obsada" — so "reż. Carla Simón – obsada: …" yields just
   *  ["Carla Simón"], and "reż. Vincent Munier - dokument - Francja - 2025 - 93 min." just
   *  ["Vincent Munier"]. Co-directors before that delimiter split on a comma. */
  private val DirectorAfterRez =
    """reż\.\s*([^–,]+?)(?=\s*(?:–|\s-\s|,|obsada|$))""".r
  /** A standalone four-digit production year (1900s/2000s). */
  private val ProductionYear = """(?<!\d)((?:19|20)\d{2})(?!\d)""".r

  /** Cast after "obsada:" up to the next en-dash or spaced hyphen. */
  private val CastAfterObsada = """obsada:\s*([^–]+?)(?=\s*(?:–|\s-\s|$))""".r
  private val RuntimeMin      = """(?<!\d)(\d{2,3})\s*min\.""".r

  def parseCast(text: String): Seq[String] =
    CastAfterObsada.findFirstMatchIn(text).toSeq.flatMap(m => ScraperParse.commaItems(m.group(1).nn)) // `.nn`: the group is mandatory

  /** The credits line's running time ("… – 2025 – 115 min."), read after the director like the year is. */
  def parseRuntime(text: String): Option[Int] =
    DirectorAfterRez.findFirstMatchIn(text).flatMap(m => RuntimeMin.findFirstMatchIn(text.substring(m.end))).map(_.group(1).nn.toInt) // `.nn`: the group is mandatory

  /** Pull the director list and production year out of a detail page's plain
   *  text (the `reż. <name> – … – <year> – … min.` credits line). Pure so it's
   *  unit-testable without HTML. */
  def parseCredits(text: String): (Seq[String], Option[Int]) =
    DirectorAfterRez.findFirstMatchIn(text) match {
      case None => (Seq.empty, None)
      case Some(m) =>
        val director = ScraperParse.commaItems(m.group(1).nn) // `.nn`: the group is mandatory
        // The year is the first standalone 19xx/20xx token AFTER the director.
        val year = ProductionYear.findFirstMatchIn(text.substring(m.end)).map(_.group(1).nn.toInt) // `.nn`: the group is mandatory
        (director, year)
    }
}
