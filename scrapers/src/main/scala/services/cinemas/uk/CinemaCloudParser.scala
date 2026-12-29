package services.cinemas.uk

import java.time.LocalDate
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeHorizon, SlotsToMovies}
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of a CinemaCloud cinema site's `/whats-on` page (Olympic Barnes, The Cinema in the Power Station, The Cinema at
 * Selfridges: one template, captured 2026-12-06). The page prints the programme twice, as a FILM tab and as a DATE tab; the
 * DATE tab (`#second-tab`) is the one with the times, a section for each day that has a screening, to the end of what the
 * venue sells (2026-12-29 and 2027-01-14 on the three), each film a row with its title, its film page, its certificate (the
 * BBFC badge) and a button for each time, linking the booking page. A button also names what is special about the screening
 * ("Preview Screening", "Q&A", a programme such as "Babes in Arms"), and says "Last Few" or "Sold Out"; the first two are kept as the
 * screening's format, the availability is not (a sold-out screening is still on).
 *
 * The FILM tab's "Coming Soon" shelf lists films with no date or time; there is nothing to show of them until they have a
 * screening, so it is not read. The page's "Events & Happenings" are bar and club nights, not films.
 *
 * A day is printed as "Sunday December 6", no year: [[UkPrintedDay]] places it in the year its weekday falls in.
 */
object CinemaCloudParser {

  /** One time button of a film's row. */
  private final case class Slot(slug: String, title: String, certificate: Option[String], dateTime: java.time.LocalDateTime, booking: Option[String], format: List[String])
    extends BookedScreening

  private val Certificate = """(?i)^(?:BBFC Cert )?(U|PG|12A?|15|18|R18)$""".r
  private val Availability = Set("sold out", "last few")

  /** The venue's films with every screening within the horizon of `today`. A page with no day sections is a broken page, not an empty programme: it throws. */
  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val days = Jsoup.parse(html, base + "/").select("#second-tab section.date-section").asScala.toSeq
    require(days.nonEmpty, s"$base/whats-on has no day sections: the site changed")
    val slots = days.flatMap(day => dayOf(day, today).filter(ScrapeHorizon.includes(today)).toSeq.flatMap(date => day.select("div[data-cc-search]").asScala.flatMap(slotsOf(_, date))))
    SlotsToMovies.fold(slots, _.slug, _.showtime)((slug, group, showtimes) =>
      CinemaMovie(Movie(title = group.first.title), cinema, filmUrl = Some(s"$base/film/$slug"), showtimes = showtimes, ageRating = group.flatMap(_.certificate).headOption))
  }

  private def dayOf(section: Element, today: LocalDate): Option[LocalDate] =
    Option(section.selectFirst(".date-day")).flatMap(heading => UkPrintedDay.MonthFirstPattern.findFirstMatchIn(heading.text.plain)).flatMap(UkPrintedDay.monthFirstDate(_, today))

  private def slotsOf(row: Element, date: LocalDate): Seq[Slot] =
    (for
      link  <- Option(row.selectFirst("h5 a[href^=/film/]")).toSeq
      slug   = link.attr("href").stripPrefix("/film/")
      title  = link.text.plain
      if title.nonEmpty
      cert   = Option(row.selectFirst("img[alt^='BBFC Cert']")).map(_.attr("alt").plain).collect { case Certificate(rating) => rating.nn }.flatMap(AgeRating.normalize) // `.nn`: the bound group is mandatory
      button <- row.select("a.btn").asScala.toSeq
      start  <- Option(button.selectFirst(".btn-times-fs")).flatMap(time => ScrapeClock.atClock(date, time.text.plain))
    yield Slot(slug, title, cert, start, Some(button.attr("abs:href")).filter(_.nonEmpty), formatOf(button)))

  /** What the button says besides its time, but not whether seats are left. */
  private def formatOf(button: Element): List[String] =
    button.select("span.opacity-7").asScala.map(_.text.plain).filter(label => label.nonEmpty && !Availability.contains(label.toLowerCase(Locale.ROOT))).toList
}
