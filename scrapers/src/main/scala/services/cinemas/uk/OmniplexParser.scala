package services.cinemas.uk

import java.time.{Instant, LocalDate}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for the pages of an Omniplex cinema site (`omniplexcinemas.co.uk/cinema/showtimes/<venue>`: the chain's PHP
 * booking site, server-rendered, one site per venue), captured 2026-12-03. A page prints ONE day:
 *
 *  - the day it prints is `var defaultDate` (the page's own date: a request names the day with `?action=processFilters&filterDate=`,
 *    and the page without it prints today);
 *  - `allowedDatesTimestamps` is the site's own calendar: the local midnight (epoch milliseconds) of EVERY day the venue
 *    has a screening on, event cinema months ahead included (Sunderland's ends 2027-05-25, a Royal Ballet relay), the
 *    list the date picker enables and nothing else;
 *  - a film is a block with its poster (its play button names the YouTube trailer), certificate, genres, running time and synopsis, then a `showTimeBox` per screening:
 *    time, booking link, room and, on a subtitled screening, a label.
 */
object OmniplexParser {

  private val DefaultDay = """var defaultDate = "(\d{4}-\d{2}-\d{2})"""".r
  private val Calendar   = """allowedDatesTimestamps = \[([\d,\s]*)\]""".r
  private val Certificate = """/images/ratings/[A-Za-z]+_([A-Za-z0-9]+)\.""".r
  private val Runtime    = """(?:(\d+)\s*hrs?)?\s*(?:(\d+)\s*mins?)?""".r
  private val BookingLink = "a[href*=/booking/seats/]"
  private val Labelled    = Map("Subtitled" -> "Subtitled")
  private val Trailer     = """playYoutubeVideo\('([^']+)'\)""".r

  /** The day the page prints. */
  def shownDay(html: String): LocalDate =
    DefaultDay.findFirstMatchIn(html).flatMap(m => ScrapeClock.isoDate(m.group(1).nn)) // `.nn`: the group is mandatory
      .getOrElse(throw new IllegalStateException("no 'defaultDate' on the Omniplex page — the template changed"))

  /** Every day the venue has a screening on, from the site's own calendar. */
  def calendar(html: String): Seq[LocalDate] =
    Calendar.findFirstMatchIn(html).map(_.group(1).nn).getOrElse(throw new IllegalStateException("no 'allowedDatesTimestamps' on the Omniplex page — the template changed")) // `.nn`: the group is mandatory
      .split(",").toSeq.map(_.trim).filter(_.nonEmpty)
      .map(millis => Instant.ofEpochMilli(millis.toLong).atZone(TimeZones.UnitedKingdom).toLocalDate).distinct.sorted

  /** The days of the calendar to ask for: those within the horizon, the day already in hand not again. */
  def daysToAsk(calendar: Seq[LocalDate], inHand: LocalDate, withinHorizon: LocalDate => Boolean): Seq[LocalDate] =
    calendar.filter(day => !day.isEqual(inHand) && withinHorizon(day))

  /** The films of the day the page prints, each with that day's screenings. */
  def films(html: String, base: String, cinema: Cinema): Seq[CinemaMovie] = {
    val day  = shownDay(html)
    val page = Jsoup.parse(html, base)
    val perDay = for
      link  <- page.select("p.font-medium > a[href*=/cinema/movie/]").asScala.toSeq
      block <- blockOf(link)
      title  = link.text.collapsedSpaces if title.nonEmpty
    yield CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = runtimeOf(block), genres = genresOf(block)),
      cinema    = cinema,
      posterUrl = Option(block.selectFirst("img[data-eventcode]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl   = Some(link.attr("abs:href")),
      synopsis  = Option(block.selectFirst(".synopsis-short")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
      trailerUrl = trailerOf(block),
      showtimes = block.select(BookingLink).asScala.toSeq.flatMap(screening(_, day)),
      ageRating = Option(block.selectFirst("img[src*=/images/ratings/]")).flatMap(rating))
    SlotsToMovies.mergeMovies(perDay, _.filmUrl)
  }

  /** A film's block: the nearest element around its title that holds its screenings. */
  private def blockOf(title: Element): Option[Element] =
    title.parents.asScala.find(!_.select(BookingLink).isEmpty)

  /** The trailer the poster's play button opens: `playYoutubeVideo('<id>')`. */
  private def trailerOf(block: Element): Option[String] =
    block.select("img[onclick*=playYoutubeVideo]").asScala.flatMap(img => Trailer.findFirstMatchIn(img.attr("onclick"))).headOption
      .map(id => s"https://www.youtube.com/watch?v=${id.group(1)}")

  private def rating(img: Element): Option[String] =
    Certificate.findFirstMatchIn(img.attr("src")).flatMap(m => AgeRating.normalize(m.group(1).nn)) // `.nn`: the group is mandatory

  private def genresOf(block: Element): Seq[String] =
    Option(block.selectFirst("img[src*=/images/ratings/]")).flatMap(img => Option(img.parent)).flatMap(row => Option(row.selectFirst("p")))
      .toSeq.flatMap(_.text.split(",").toSeq.map(_.collapsedSpaces).filter(_.nonEmpty))

  private def runtimeOf(block: Element): Option[Int] =
    Option(block.selectFirst("div.whitespace-nowrap > p")).flatMap { p =>
      val m = Runtime.pattern.matcher(p.text.trim)
      Option.when(m.matches) {
        def part(group: Int) = Option(m.group(group)).map(_.toInt).getOrElse(0)
        part(1) * 60 + part(2)
      }.filter(_ > 0)
    }

  /** A screening box as the day's showtime: its time, booking link, room and the label of a subtitled screening. */
  private def screening(link: Element, day: LocalDate): Option[Showtime] = for
    box   <- Option(link.selectFirst("div.showTimeBox"))
    clock <- Option(box.selectFirst("h4.bigText")).map(_.text)
    start <- ScrapeClock.atClock(day, clock)
  yield Showtime(
    dateTime   = start,
    bookingUrl = Some(link.attr("abs:href")),
    room       = Option(box.selectFirst(".bottomSection .shrink-0 p")).map(_.text.collapsedSpaces).filter(_.nonEmpty),
    format     = Option(box.selectFirst(".midSection")).map(_.text.collapsedSpaces).flatMap(Labelled.get).toList)
}
