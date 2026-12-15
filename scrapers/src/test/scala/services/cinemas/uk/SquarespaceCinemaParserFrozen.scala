package services.cinemas.uk

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.Locale

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeHorizon, SlotsToMovies}
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of a Squarespace events collection of a UK cinema (the Robert Burns Centre Film Theatre's `/all-listings?format=json`,
 * captured 2026-12-04): `upcoming` is EVERY future event, one for each screening, with
 *
 *  - `title`: the film with the venue's own decoration ("EVENT CINEMA | …", "… (15) | Monday Night Film Club", "(cert tbc)");
 *  - `startDate`: epoch milliseconds, read in the UK;
 *  - `tags`: the certificate, genres mixed with themes ("December", "Power") and kinds ("school screening", "subtitled");
 *  - `excerpt`: the synopsis; `assetUrl`: the poster; `fullUrl`: the event's page; `body`: the page's blocks, one of them the
 *    TicketSource shop script that sells the screening.
 *
 * A school screening is booked by schools and listed on no public day. It offers no cast, director, year or country.
 */
object SquarespaceCinemaParserFrozen {

  private final case class Slot(title: String, event: JsObject, rating: Option[String], dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening {
    def format: List[String] = Nil
  }

  private val Decoration = """(?i)^(?:event cinema|school screening|wee film club)\s*[|:\-]+\s*""".r
  private val Certificate = """(?i)\s*\((U|PG|12A?\+?|15\+?|18\+?|N/C\s*\d+\+?|cert[^)]*)\)""".r
  private val Shop       = """https://www\.ticketsource\.co\.uk/ticketshop/[^"'\s<>]+""".r
  /** The film genres a tag may name (the tags also hold themes and months): the venue's spelling, "animated" as Animation. */
  private val Genres    = Map("action" -> "Action", "animated" -> "Animation", "animation" -> "Animation", "comedy" -> "Comedy", "crime" -> "Crime", "documentary" -> "Documentary",
    "drama" -> "Drama", "family" -> "Family", "fantasy" -> "Fantasy", "horror" -> "Horror", "musical" -> "Musical", "romance" -> "Romance", "thriller" -> "Thriller")

  /** The collection's screenings from `today` on, one film for each cleaned title. */
  def films(json: String, origin: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val upcoming = (Json.parse(json) \ "upcoming").validate[Seq[JsObject]].getOrElse(throw new IllegalArgumentException("no 'upcoming' events array — not a Squarespace events collection"))
    val slots = for {
      event <- upcoming
      if !tags(event).contains("school screening")
      raw   <- jsonText(event \ "title").map(_.plain).toSeq
      when  <- (event \ "startDate").asOpt[Long].map(ms => LocalDateTime.ofInstant(Instant.ofEpochMilli(ms), models.TimeZones.UnitedKingdom).withSecond(0).withNano(0)).toSeq
      if ScrapeHorizon.includes(today)(when.toLocalDate)
      title  = titleOf(Jsoup.parse(raw).text.plain)
      if title.nonEmpty
    } yield Slot(title, event, ratingOf(raw), when, booking(event, origin))
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => movie(title, group, origin, showtimes, cinema))
  }

  private def tags(event: JsObject): Seq[String] = (event \ "tags").asOpt[Seq[String]].getOrElse(Nil).map(_.toLowerCase(Locale.ROOT))

  /** The film's name: the venue's prefix and everything from the certificate on cut off. */
  private def titleOf(raw: String): String = {
    val undecorated = Decoration.replaceFirstIn(raw, "")
    Certificate.findFirstMatchIn(undecorated).fold(undecorated)(m => undecorated.substring(0, m.start)).trim
  }

  private def ratingOf(raw: String): Option[String] =
    Certificate.findFirstMatchIn(raw).map(_.group(1)).map(_.replaceFirst("""(?i)^N/C\s*""", "").stripSuffix("+")).flatMap(AgeRating.normalize).filterNot(_.startsWith("CERT"))

  private def booking(event: JsObject, origin: String): Option[String] =
    jsonText(event \ "body").flatMap(Shop.findFirstIn).orElse(jsonText(event \ "fullUrl").map(path => if (path.startsWith("http")) path else origin + path))

  private def movie(title: String, group: SlotsToMovies.SlotGroup[Slot], origin: String, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val event = group.first.event
    CinemaMovie(
      movie     = Movie(title = title, genres = tags(event).flatMap(Genres.get).distinct, rawTitle = jsonText(event \ "title").map(_.plain).filter(_ != title)),
      cinema    = cinema,
      posterUrl = jsonText(event \ "assetUrl"),
      filmUrl   = jsonText(event \ "fullUrl").map(path => if (path.startsWith("http")) path else origin + path),
      synopsis  = group.flatMap(slot => jsonText(slot.event \ "excerpt")).map(html => Jsoup.parse(html).text.plain).find(_.nonEmpty),
      showtimes = showtimes,
      ageRating = group.flatMap(_.rating).headOption)
  }
}
