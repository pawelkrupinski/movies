package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeHorizon, SlotsToMovies}
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of The Fullarton's own site (`thefullarton.co.uk`, captured 2026-12-04): its home page holds a card for each
 * event: the poster (its path names the event's page), the certificate icon, the title, every date ("Sat 5 December 7:00pm"),
 * "Event Type: Cinema - Comedy", "Run Time: 1h 38m", a synopsis and a trailer (in the page's scripts' buttons) and the
 * TicketSource link that sells every one of its dates. A card is a screening: a film, a live broadcast of a play, opera or
 * ballet. It offers no cast, director, year or country.
 */
object FullartonParser {

  private final case class Slot(dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening { def format: List[String] = Nil }

  private val Trailer  = """https://(?:www\.)?youtube\.com/embed/[\w-]+""".r
  private val Hours    = """(\d+)\s*h""".r
  private val Minutes  = """(\d+)\s*m\b""".r
  private val EventDir = """/events/([^/]+)/""".r

  /** The home page's events from `today` on. */
  def films(home: String, origin: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val doc   = Jsoup.parse(home, origin + "/")
    val cards = doc.select("div.event-card").asScala.toSeq
    require(cards.nonEmpty, "The Fullarton's home page has no event cards — the site changed")
    cards.flatMap(card(_, origin, cinema, today))
  }

  private def card(card: Element, origin: String, cinema: Cinema, today: LocalDate): Option[CinemaMovie] = {
    val booking = Option(card.selectFirst("a[href*=ticketsource]")).map(_.attr("abs:href"))
    val days    = card.select("ul > li").asScala.toSeq.flatMap(item => slotOf(item.text.plain, today)).map { case (day, time) => Slot(day.atTime(time), booking) }
    val title   = Option(card.selectFirst("h3")).map(_.text.plain).filter(_.nonEmpty)
    title.filter(_ => days.nonEmpty).flatMap(name => SlotsToMovies.fold(days, _ => name, _.showtime)((_, _, showtimes) => movie(name, card, origin, showtimes, cinema)).headOption)
  }

  private def slotOf(item: String, today: LocalDate): Option[(LocalDate, java.time.LocalTime)] =
    UkPrintedDay.Pattern.findFirstMatchIn(item).flatMap(m => UkPrintedDay.date(m, today).zip(ScrapeClock.meridiemClockIn(item.substring(m.end))).headOption)
      .filter { case (day, _) => ScrapeHorizon.includes(today)(day) }

  private def movie(title: String, card: Element, origin: String, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val poster = Option(card.selectFirst("img[alt~=showing at]")).map(_.attr("abs:src")).filter(_.nonEmpty)
    val facts  = card.select("p").asScala.toSeq.map(_.text.plain)
    def fact(label: String) = facts.collectFirst { case line if line.startsWith(label) => line.stripPrefix(label).trim }
    CinemaMovie(
      movie      = Movie(title = title, runtimeMinutes = fact("Run Time:").flatMap(runtime), genres = fact("Event Type:").toSeq.flatMap(genres)),
      cinema     = cinema,
      posterUrl  = poster,
      filmUrl    = poster.flatMap(EventDir.findFirstMatchIn(_)).map(slug => s"$origin/events/${slug.group(1)}"),
      synopsis   = Some(card.select("div.modal-body-text p").asScala.map(_.text.plain).filter(_.nonEmpty).mkString("\n\n")).filter(_.nonEmpty),
      showtimes  = showtimes,
      trailerUrl = Trailer.findFirstIn(card.outerHtml),
      ageRating  = Option(card.selectFirst("img.bbfc-rating-icon")).map(_.attr("alt").stripPrefix("BBFC Rating:").trim).flatMap(AgeRating.normalize))
  }

  /** "1h 38m", "2h 6m (inc Interval)", "3h (inc interval) TBC": the hours and minutes; none for "To Be Advised". */
  private def runtime(text: String): Option[Int] = {
    val total = Hours.findFirstMatchIn(text).map(_.group(1).toInt * 60).getOrElse(0) + Minutes.findFirstMatchIn(text).map(_.group(1).toInt).getOrElse(0)
    Some(total).filter(_ > 0)
  }

  /** "Cinema - Sci-fi/Action": a film's genres; a live broadcast's type ("Opera - Filmed Live") names none. */
  private def genres(eventType: String): Seq[String] =
    Some(eventType).filter(_.startsWith("Cinema - ")).toSeq.flatMap(_.stripPrefix("Cinema - ").split("/").toSeq).map(_.trim).filter(_.nonEmpty)
}
