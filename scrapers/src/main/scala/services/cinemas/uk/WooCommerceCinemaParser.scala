package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeDates, ScrapeHorizon, SlotsToMovies}
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.uk.UkText.{hoursAndMinutes, plain}

/**
 * Pure reading of a cinema's WooCommerce products (North Bay Playhouse, captured 2026-12-04): each product is one screening.
 * Its `content` opens with the film's title (an `h2`), then "Wednesday 9 December 2026, 3:00pm" (a "matinee" may follow),
 * "Certificate: 12A · 152 minutes" and the synopsis; its `link` is the page that sells the ticket and its featured media the
 * poster. A product that carries no film heading and printed date is not a screening of a film and is left out (an old
 * hand-made listing, a bingo night). It offers no cast, director, year or genre.
 */
object WooCommerceCinemaParser {

  private final case class Slot(title: String, product: JsValue, dateTime: LocalDateTime) extends BookedScreening {
    def booking: Option[String] = jsonText(product \ "link")
    def format: List[String]    = Nil
  }

  private val Printed     = ("""(?i)\b(?:mon|tues?|wed(?:nes)?|thu(?:rs)?|fri|sat(?:ur)?|sun)[a-z]*\s+(\d{1,2})\s+([a-z]+)\s+(\d{4})\b[^0-9]{0,6}""" + """(\d{1,2}(?:[:.]\d{2})?\s*[ap]m)""").r
  private val Certificate = """(?i)Certificate:?\s*(U|PG|12A?|15|18)\b""".r

  /** The id of the category the `?slug=` request found. */
  def categoryId(body: String): Int =
    Json.parse(body).as[JsArray].value.headOption.flatMap(category => (category \ "id").asOpt[Int]).getOrElse(throw new IllegalStateException("the site has no `films` product category"))

  /** The number of products one page's body lists. */
  def size(body: String): Int = Json.parse(body).as[JsArray].value.size

  /** The pages' screenings from `today` on, one film for each title. */
  def films(pages: Seq[String], cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val products = pages.flatMap(body => Json.parse(body).as[JsArray].value)
    val slots    = products.flatMap(slot).filter(slot => ScrapeHorizon.includes(today)(slot.dateTime.toLocalDate))
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => movie(title, group, showtimes, cinema))
  }

  private def body(product: JsValue): Document = Jsoup.parse(jsonText(product \ "content" \ "rendered").getOrElse(""))

  private def slot(product: JsValue): Option[Slot] = {
    val page = body(product)
    for {
      title <- Option(page.selectFirst("h2")).map(_.text.plain).filter(_.nonEmpty)
      m     <- Printed.findFirstMatchIn(page.text.plain)
      month <- ScrapeDates.englishMonth(m.group(2))
      day   <- Try(LocalDate.of(m.group(3).toInt, month, m.group(1).toInt)).toOption
      time  <- ScrapeClock.meridiemClockIn(m.group(4))
    } yield Slot(title, product, day.atTime(time))
  }

  private def movie(title: String, group: Seq[Slot], showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val product = group.head.product
    val page    = body(product)
    val facts   = page.select("p").eachText.asScala.toSeq.map(_.plain)
    CinemaMovie(
      movie     = Movie(title = title, runtimeMinutes = facts.collectFirst { case line if line.startsWith("Certificate") => line }.flatMap(_.hoursAndMinutes)),
      cinema    = cinema,
      posterUrl = jsonText(product \ "_embedded" \ "wp:featuredmedia" \ 0 \ "source_url"),
      filmUrl   = jsonText(product \ "link"),
      synopsis  = facts.find(line => line.length > 40 && !line.startsWith("Certificate") && Printed.findFirstIn(line).isEmpty).map(_.trim),
      showtimes = showtimes,
      ageRating = facts.flatMap(line => Certificate.findFirstMatchIn(line)).headOption.flatMap(m => AgeRating.normalize(m.group(1))))
  }
}
