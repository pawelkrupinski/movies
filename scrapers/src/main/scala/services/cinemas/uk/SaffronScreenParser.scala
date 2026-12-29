package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.time.format.DateTimeFormatter

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeHorizon, ScraperParse, SiteFilmId, SlotsToMovies}
import services.cinemas.uk.SaffronScreenWire.{Film, Screening}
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
object SaffronScreenParser {

  private final case class Slot(filmId: SiteFilmId, dateTime: LocalDateTime, booking: Option[String]) extends BookedScreening {
    override def format: List[String] = Nil
  }

  private val TimeFormat = DateTimeFormatter.ofPattern("dd-MM-yyyy HH:mm:ss")
  private val Year       = """^\s*(\d{4})\b""".r

  /** One page of the screening collection (a JSON array) as its screenings. */
  def screeningPage(page: String): Seq[Screening] = Json.parse(page).as[Seq[Screening]]

  /** One page of the film collection (a JSON array) as its films. */
  def filmPage(page: String): Seq[Film] = Json.parse(page).as[Seq[Film]]

  /** The venue's films with their screenings within the horizon of `today`, joined by `film_id`; a film nothing is on sale for is no listing. */
  def films(screenings: Seq[Screening], films: Seq[Film], cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    require(screenings.nonEmpty && films.nonEmpty, "Saffron Screen's screening or film collection is empty — the site changed")
    val catalogue = films.flatMap(film => film.filmId.map(_ -> film)).toMap
    val slots = for
      screening <- screenings
      id        <- screening.filmId.toSeq if catalogue.contains(id)
      start     <- screening.time.flatMap(time => TimeValue.of(LocalDateTime.parse(time, TimeFormat))).toSeq
      if ScrapeHorizon.includes(today)(start.toLocalDate)
    yield Slot(id, start, screening.bookingUrl)
    SlotsToMovies.fold(slots, _.filmId, _.showtime)((id, _, showtimes) => movie(catalogue(id), showtimes, cinema))
  }

  private def movie(film: Film, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val details = film.details.getOrElse("")
    CinemaMovie(
      movie      = Movie(
        title          = Jsoup.parse(film.title.getOrElse("")).text,
        runtimeMinutes = ScraperParse.minutesIn(details),
        releaseYear    = Year.findFirstMatchIn(details).map(_.group(1).nn.toInt)), // `.nn`: the group is mandatory
      cinema     = cinema,
      posterUrl  = film.image,
      filmUrl    = film.link,
      synopsis   = film.description.map(html => Jsoup.parse(html).text).filter(_.nonEmpty),
      cast       = film.cast.toSeq.flatMap(ScraperParse.commaItems),
      director   = film.director.toSeq.flatMap(ScraperParse.commaItems),
      showtimes  = showtimes,
      trailerUrl = film.trailerYoutubeId.map(id => s"https://www.youtube.com/watch?v=${id.value}"),
      ageRating  = film.certificate.flatMap(AgeRating.normalize))
  }
}
