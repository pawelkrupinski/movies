package services.cinemas.uk

import java.time.{LocalDate, Month}
import java.time.format.TextStyle
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import services.cinemas.common.{AgeRating, ScrapeClock, ScrapeDates, ScrapeHorizon, ScraperParse}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for a venue on Tapos's own cinema site template (Rex Elland, Roxy Ulverston, Picture House Keighley, Cottage Road
 * Leeds, Plaza Skipton: five sister venues, one template, `<venue>.co.uk`), captured 2026-12-05:
 *
 *  - the programme pages `/` (now showing), `/coming-soon` and `/event-cinema`: a `div.programme-film` a film, with its poster,
 *    BBFC certificate, a cut synopsis and, when screenings are on sale, a link per next screening (a coming-soon card with only
 *    an expected date has none);
 *  - `/film/<slug>`: the film's page, with EVERY screening (a `section.film2-date-card` a day, "Saturday, December 5th", a
 *    `a.perfbtn` a time, "14:30" or "10:30 = Santa Special" whose label is the venue's own note on the screening), the
 *    synopsis, running time, genre, director and actors ("A | B"), certificate and the trailer.
 *
 * The site states no year, country or original title.
 */
object TaposProgrammeParser {

  /** A programme page's film: where its own page is and whether any screening is on sale (the page is read only then). */
  final case class Card(title: String, url: String, hasScreenings: Boolean)

  private val Day = """(?i)(\p{L}+),?\s+(\p{L}+)\s+(\d{1,2})(?:st|nd|rd|th)?""".r

  /** The films a programme page lists. */
  def cards(html: String, base: String): Seq[Card] = {
    val page = Jsoup.parse(html, base)
    require(Option(page.selectFirst("div.programme-section, section.programme-section")).isDefined, s"no '.programme-section' on the Tapos page $base — the template changed")
    for
      card  <- page.select("div.programme-film").asScala.toSeq
      link  <- Option(card.selectFirst("h3.programme-film-title a[href]")).toSeq
      title  = link.text.collapsedSpaces if title.nonEmpty
    yield Card(title, link.attr("abs:href"), Option(card.selectFirst("a.programme-performance-time[href]")).isDefined)
  }

  /** The film as the venue lists it, from its own page: every screening within the horizon of `today`, and every fact the page
   *  states. None when no screening is on sale within the horizon. */
  def film(html: String, url: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val page = Jsoup.parse(html, url)
    for
      title <- Option(page.selectFirst("div.film2-heading h2")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
      facts  = factsOf(page)
      shown  = showtimes(page, today) if shown.nonEmpty
    yield CinemaMovie(
      movie      = Movie(title = title, runtimeMinutes = facts.get("Running time").flatMap(ScraperParse.minutesIn), genres = facts.get("Genre").toSeq.flatMap(_.split("/").toSeq.flatMap(ScraperParse.creditItems))),
      cinema     = cinema,
      posterUrl  = Option(page.selectFirst("img.film2-poster[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl    = Some(url),
      synopsis   = Option(page.selectFirst("p.film2-synopsis")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
      cast       = facts.get("Actors").toSeq.flatMap(ScraperParse.creditItems),
      director   = facts.get("Director").toSeq.flatMap(ScraperParse.creditItems),
      showtimes  = shown,
      trailerUrl = Option(page.selectFirst("div.trailer-frame iframe[data-src]")).map(_.attr("data-src").trim).filter(_.nonEmpty),
      ageRating  = facts.get("Certificate").flatMap(AgeRating.normalize))
  }

  private def showtimes(page: Document, today: LocalDate): Seq[Showtime] =
    for
      card   <- page.select("section.film2-date-card").asScala.toSeq
      day    <- Option(card.selectFirst("h4")).flatMap(heading => dayOf(heading.text, today)).toSeq if ScrapeHorizon.includes(today)(day)
      button <- card.select("a.perfbtn[href]").asScala.toSeq
      time   <- ScrapeClock.meridiemClockIn(button.text).toSeq
    yield Showtime(dateTime = day.atTime(time), bookingUrl = Some(button.attr("abs:href")))

  /** "Saturday, December 5th": the first date from `today` on that has the month, the day and the weekday. */
  private[uk] def dayOf(heading: String, today: LocalDate): Option[LocalDate] =
    Day.findFirstMatchIn(heading).flatMap { m =>
      for
        month <- Month.values.find(_.getDisplayName(TextStyle.FULL, Locale.ENGLISH).equalsIgnoreCase(m.group(2)))
        day   <- m.group(3).nn.toIntOption // `.nn`: the group is mandatory
        date  <- ScrapeDates.monthDay(day, month.getValue).flatMap(ScrapeDates.upcomingDate(_, today)) if date.getDayOfWeek.getDisplayName(TextStyle.FULL, Locale.ENGLISH).equalsIgnoreCase(m.group(1))
      yield date
    }

  /** The film page's facts list (`<dt>Running time</dt><dd>103 mins</dd>`): the ones with a value. */
  private def factsOf(page: Document): Map[String, String] =
    page.select("dl.film2-facts > div").asScala.flatMap { row =>
      for
        label <- Option(row.selectFirst("dt")).map(_.text.trim)
        value <- Option(row.selectFirst("dd")).map(_.text.collapsedSpaces).filter(_.nonEmpty)
      yield label -> value
    }.toMap

}
