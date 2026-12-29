package services.cinemas.uk

import tools.LibraryEquality.given

import java.time.{DayOfWeek, LocalDate, LocalDateTime, LocalTime, Period}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeDates, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure parser for The Nickel's home page (`thenickel.co.uk`, a Next.js page rendered whole, 2026-12-04): a card per
 * SCREENING, each an `a[href=/screening/N]` with the film's title, "(1980, Japan/USA, Kenji Misumi and Robert Houston)",
 * its synopsis, runtime and certificate, and the day ("Friday 4/12": no year) with the times the bar opens ("Bar 3:50pm")
 * and the film starts ("Film 4:20pm"), then the print ("Digital"). The year is the film's own (a repertory programme: "1980"), never a booking date. A film shown twice is two cards: folded by title. The page is the programme the venue
 * has published (2026-12-04: to the 31st); its calendar page is one image.
 */
object NickelLondonParser {

  private final case class Slot(card: Element, title: String, dateTime: LocalDateTime, booking: Option[String], format: List[String]) extends BookedScreening

  private val Credits = """\(\s*(\d{4})\s*,\s*(.*?)\s*\)""".r
  private val Day     = """(\w+)\s+(\d{1,2})/(\d{1,2})""".r
  private val Minutes = """Runtime:\s*(\d+)""".r

  def films(html: String, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val page  = Jsoup.parse(html, base)
    val cards = page.select("section:has(p.font-bold)").asScala.toSeq
    require(cards.nonEmpty, s"no screening cards on The Nickel page $base — the template changed")
    val slots = for
      card  <- cards
      title <- Option(card.selectFirst("p.font-bold")).map(_.text.collapsedSpaces).filter(_.nonEmpty).toSeq
      when  <- Option(card.selectFirst("div.md\\:col-span-2")).toSeq
      day   <- dayOf(when.text, today).toSeq if ScrapeHorizon.includes(today)(day)
      film  <- filmTime(when).toSeq
      start <- (film +: otherTimes(when)).distinct
    yield Slot(card, title, day.atTime(start), if start == film then bookingOf(card) else None, formatOf(when))
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => movie(title, group.first.card, showtimes, cinema))
  }

  /** The card's booking page: the link wrapping it, or (a day with several times) the one inside it, for the time the film card names. */
  private def bookingOf(card: Element): Option[String] =
    Option(card.parent).filter(_.tagName == "a").orElse(Option(card.selectFirst("a[href^=/screening/]"))).map(_.attr("abs:href")).filter(_.nonEmpty)

  private def movie(title: String, card: Element, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val credits = Option(card.selectFirst("p.italic")).flatMap(p => Credits.findFirstMatchIn(p.text))
    val (countries, directors) = credits.fold((Seq.empty[String], Seq.empty[String]))(m => countriesAndDirectors(m.group(2).nn)) // `.nn`: the group is mandatory
    CinemaMovie(
      movie     = Movie(
        title          = title,
        runtimeMinutes = Minutes.findFirstMatchIn(card.text).map(_.group(1).nn.toInt).filter(_ > 0), // `.nn`: the group is mandatory
        releaseYear    = credits.map(_.group(1).nn.toInt), // `.nn`: the group is mandatory
        countries      = countries),
      cinema    = cinema,
      posterUrl = Option(card.selectFirst("img[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
      filmUrl   = bookingOf(card),
      synopsis  = Option(card.selectFirst("div.whitespace-pre-wrap")).map(_.wholeText.collapsedSpaces).filter(_.nonEmpty),
      director  = directors,
      showtimes = showtimes,
      ageRating = card.select("div").asScala.map(_.ownText).find(_.startsWith("Certificate:")).map(_.stripPrefix("Certificate:").trim).flatMap(AgeRating.normalize))
  }

  /** The credits after the year: the countries ("Japan/USA", or a co-production's "France, Belgium, Luxembourg"), then
   *  the directors ("Kenji Misumi and Robert Houston"). The first field is always the countries; each next one is too
   *  while every name in it is a country. */
  private def countriesAndDirectors(credits: String): (Seq[String], Seq[String]) = {
    val fields = credits.split(",").toSeq.map(_.trim).filter(_.nonEmpty)
    val names  = (field: String) => field.split("/").toSeq.map(_.trim).filter(_.nonEmpty)
    val countryFields = fields.take(1) ++ fields.drop(1).takeWhile(field => names(field).forall(CountryNames.isCountry))
    (countryFields.flatMap(names), fields.drop(countryFields.size).mkString(", ").split(" and |, ").toSeq.map(_.trim).filter(_.nonEmpty))
  }

  /** "Friday 4/12" as the first such date from `today` on whose weekday it is. */
  private def dayOf(text: String, today: LocalDate): Option[LocalDate] =
    Day.findFirstMatchIn(text).flatMap { m =>
      for
        weekday <- DayOfWeek.values.find(_.name.equalsIgnoreCase(m.group(1)))
        monthDay <- ScrapeDates.monthDay(m.group(2).nn.toInt, m.group(3).nn.toInt) // `.nn`: the groups read here are mandatory
        date     <- ScrapeDates.upcomingDate(monthDay, today, Period.ZERO) if date.getDayOfWeek == weekday
      yield date
    }

  /** The print the screening is shown on (the line after the film's time: "Digital", "35mm"). */
  private def formatOf(when: Element): List[String] =
    when.select("div").asScala.map(_.ownText.trim).dropWhile(!_.startsWith("Film ")).drop(1).filterNot(text => text.isEmpty || text.startsWith("Book")).toList

  /** The time the film starts ("Film 4:20pm"), not the bar's. */
  private def filmTime(when: Element): Option[LocalTime] =
    when.select("div").asScala.map(_.ownText.trim).find(_.startsWith("Film ")).flatMap(text => ScrapeClock.meridiemClockIn(text))

  /** A day with several screenings lists each time as a button (the card names one; the others' pages are not on the page). */
  private def otherTimes(when: Element): Seq[LocalTime] =
    when.select("button").asScala.flatMap(button => ScrapeClock.meridiemClockIn(button.text)).toSeq
}
