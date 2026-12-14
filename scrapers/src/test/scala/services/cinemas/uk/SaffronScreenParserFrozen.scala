package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.time.format.DateTimeFormatter

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeHorizon, ScraperParse, SiteFilmId, SlotsToMovies}
import tools.TimeValue

/**
 * Pure reading of Saffron Screen's two WordPress REST collections (`saffronscreen.com/wp-json/wp/v2/screening` and `/film`,
 * the very data its booking page's `film-listing` component draws, captured 2026-12-04):
 *
 *  - a screening: its `film_id`, its `time` ("02-01-2027 10:00:00", the venue's wall clock), its Veezi `booking_url` and a
 *    `features` list of codes (a relaxed screening, a dementia-friendly one) whose names only the site's script holds, so no
 *    format is read from it. The collection holds every screening published, past ones included (121 at 2026-12-04, to
 *    2027-05-30);
 *  - a film: its title, certificate, director, cast, language (no field in the model), poster `image`, `description`, a
 *    `details` line ("1992 | 89 mins | Subtitling Glasses Unavailable": the film's own year, then the running time) and the
 *    `trailer_id` of a YouTube video. Its `tags` are icon codes of the page's legend, not genres, and are not read.
 */
object SaffronScreenParserFrozen {

  private final case class Slot(filmId: SiteFilmId, dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening {
    override def format: List[String] = Nil
  }

  private val TimeFormat = DateTimeFormatter.ofPattern("dd-MM-yyyy HH:mm:ss")
  private val Year       = """^\s*(\d{4})\b""".r

  /** One page of a collection (a JSON array) as its objects. */
  def items(page: String): Seq[JsValue] = Json.parse(page).as[Seq[JsValue]]

  /** The venue's films with their screenings within the horizon of `today`, joined by `film_id`; a film nothing is on sale for is no listing. */
  def films(screenings: Seq[JsValue], films: Seq[JsValue], cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    require(screenings.nonEmpty && films.nonEmpty, "Saffron Screen's screening or film collection is empty — the site changed")
    val catalogue = films.flatMap(film => text(film \ "film_id").map(id => SiteFilmId(id) -> film)).toMap
    val slots = for {
      screening <- screenings
      id        <- text(screening \ "film_id").map(SiteFilmId(_)).toSeq if catalogue.contains(id)
      start     <- text(screening \ "time").flatMap(time => TimeValue.of(LocalDateTime.parse(time, TimeFormat))).toSeq
      if ScrapeHorizon.includes(today)(start.toLocalDate)
    } yield Slot(id, start, text(screening \ "booking_url"))
    SlotsToMovies.fold(slots, _.filmId, _.showtime)((id, _, showtimes) => movie(catalogue(id), showtimes, cinema))
  }

  private def movie(film: JsValue, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val details = text(film \ "details").getOrElse("")
    CinemaMovie(
      movie      = Movie(
        title          = Jsoup.parse(text(film \ "title" \ "rendered").getOrElse("")).text,
        runtimeMinutes = ScraperParse.minutesIn(details),
        releaseYear    = Year.findFirstMatchIn(details).map(_.group(1).toInt)),
      cinema     = cinema,
      posterUrl  = text(film \ "image"),
      filmUrl    = text(film \ "link"),
      synopsis   = text(film \ "description").map(html => Jsoup.parse(html).text).filter(_.nonEmpty),
      cast       = text(film \ "cast").toSeq.flatMap(ScraperParse.commaItems),
      director   = text(film \ "director").toSeq.flatMap(ScraperParse.commaItems),
      showtimes  = showtimes,
      trailerUrl = text(film \ "trailer_id").map(id => s"https://www.youtube.com/watch?v=$id"),
      ageRating  = (film \ "certificate").toOption.flatMap(scalar).flatMap(AgeRating.normalize))
  }

  /** A string or number field as text ("pg", 15). */
  private def scalar(value: JsValue): Option[String] = value match {
    case JsString(text) => Some(text.trim).filter(_.nonEmpty)
    case JsNumber(number) => Some(number.toString)
    case _ => None
  }

  private def text(path: JsLookupResult): Option[String] = path.asOpt[String].map(_.trim).filter(_.nonEmpty)
}
