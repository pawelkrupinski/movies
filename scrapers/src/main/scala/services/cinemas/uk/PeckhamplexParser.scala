package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeDates, ScrapeHorizon, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * Pure reading of Peckhamplex's own site (`peckhamplex.london`, captured 2026-12-04):
 *
 *  - `/api/v1/film/by/dates`: EVERY day with a screening (a day of 2026-12-04's list: to 2027-05-11, gaps and all), each day
 *    its films by the Veezi film id, each film its sessions: title, Veezi checkout link, time ("14:50") and the
 *    `autism` / `hoh` (hard of hearing) / `wwb` (Watch with Baby) screening flags. The day is a heading ("Friday 4th December 2026");
 *  - the home page's "out now" slider, a card a film now showing with its certificate, poster and film page (the API has
 *    none of them), matched to the API's film by its title.
 */
object PeckhamplexParser {

  private final case class Slot(title: String, dateTime: LocalDateTime, booking: Option[String], format: List[String]) extends BookedScreening

  private val Day = """(\d+)(?:st|nd|rd|th)\s+([A-Za-z]+)\s+(\d{4})""".r

  /** What the home page says of a film now showing. */
  final case class Card(title: String, certificate: Option[String], posterUrl: Option[String], filmUrl: Option[String])

  /** The home page's film cards. */
  def cards(home: String, base: String): Seq[Card] = {
    val page  = Jsoup.parse(home, base)
    val items = page.select("#out-now-slider li").asScala.toSeq
    require(items.nonEmpty, s"no '#out-now-slider' films on the Peckhamplex page $base — the template changed")
    items.flatMap { item =>
      Option(item.selectFirst(".film-title")).map(_.text.collapsedSpaces).filter(_.nonEmpty).map(title => Card(
        title,
        Option(item.selectFirst(".rating img[src]")).map(_.attr("src").replaceAll("^.*/|\\.[a-z]+$", "")).flatMap(AgeRating.normalize),
        Option(item.selectFirst("img.poster[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
        Option(item.selectFirst("a[href]")).map(_.attr("abs:href")).filter(_.nonEmpty)))
    }
  }

  /** The venue's films with every session of the answer within the horizon of `today`. */
  def films(answer: String, cards: Seq[Card], cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val byTitle = cards.map(card => card.title.toLowerCase(Locale.ROOT) -> card).toMap
    val days    = Json.parse(answer).as[JsObject].fields.toSeq
    val slots = for {
      (heading, day) <- days
      date           <- dayOf(heading).toSeq if ScrapeHorizon.includes(today)(date)
      session        <- day.as[JsObject].values.toSeq.flatMap(_.as[Seq[JsValue]])
      title          <- (session \ "title").asOpt[String].map(_.collapsedSpaces).toSeq
      start          <- (session \ "time").asOpt[String].flatMap(ScrapeClock.atClock(date, _)).toSeq
    } yield Slot(title, start, (session \ "url").asOpt[String], formats(session))
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, _, showtimes) => {
      val card = byTitle.get(title.toLowerCase(Locale.ROOT))
      CinemaMovie(Movie(title = title), cinema, card.flatMap(_.posterUrl), card.flatMap(_.filmUrl), showtimes = showtimes, ageRating = card.flatMap(_.certificate))
    })
  }

  private def dayOf(heading: String): Option[LocalDate] =
    Day.findFirstMatchIn(heading).flatMap(m => ScrapeDates.englishMonth(m.group(2)).flatMap(month => Try(LocalDate.of(m.group(3).toInt, month, m.group(1).toInt)).toOption))

  private def formats(session: JsValue): List[String] =
    List("autism" -> "Autism Friendly", "hoh" -> "Hard of Hearing", "wwb" -> "Watch with Baby").collect { case (flag, label) if (session \ flag).asOpt[Boolean].contains(true) => label }
}
