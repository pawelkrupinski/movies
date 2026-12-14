package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime, LocalTime}

import models.*
import play.api.libs.json.*
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeHorizon, SlotsToMovies}
import tools.TimeValue

/**
 * Pure reading of the one data file behind Electric Cinema's programme pages (`electriccinema.co.uk/data/data.json`, which the
 * site's script fetches, captured 2026-12-04): BOTH venues (Portobello 603, White City 602) in a single object, with
 *
 *  - `films`: each film's title, poster `image` (a path), `link` (its film page), `rating`, `short_synopsis`, `director`,
 *    `trailer` (a YouTube link) and `premiere` (a date: Elf "2003-11-28", It's a Wonderful Life "1946-12-01", yet a re-release
 *    of a new print would also carry its opening, so it is only [[Movie.releaseYearUpperBound]], never `releaseYear`);
 *  - `screenings`: every one on the programme (22 days, to 2026-12-31): its film, day `d`, time `t` (the venue's wall clock),
 *    cinema, `sn` (the screen), `st` (a special screening: "BABY" Parent & Baby, "KC" Electric Kids Club, "SE" Electric
 *    Selects, "EA" Electric Subtitled, named by `screeningTypes`), `link` (`/tickets/<id>`, false when not on sale) and a
 *    `message` ("This screening is sold out.", "Ticket sales have closed for this screening").
 *
 * A sold-out screening is still a screening (no booking link); one whose sales have closed (it has begun) is not listed. The
 * feed offers no cast, runtime, year (other than the premiere), country or genre.
 */
object ElectricCinemaParserFrozen {

  private final case class Slot(film: String, dateTime: LocalDateTime, booking: Option[String], format: List[String], room: Option[String]) extends BookedScreening {
    override def showtime: Showtime = Showtime(dateTime, booking, room, format)
  }

  /** The venue's (`cinemaId`'s) films with their screenings within the horizon of `today`. */
  def films(data: String, cinemaId: ElectricCinemaId, base: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val root      = Json.parse(data)
    val catalogue = (root \ "films").asOpt[JsObject].map(_.value.toMap).getOrElse(Map.empty)
    val types     = (root \ "screeningTypes").asOpt[JsObject].map(_.value.toMap).getOrElse(Map.empty)
    require(catalogue.nonEmpty, "no films in Electric Cinema's data file — the site changed")
    val slots = for {
      screening <- (root \ "screenings").asOpt[JsObject].map(_.value.values.toSeq).getOrElse(Nil)
      if text(screening \ "cinema").contains(cinemaId) && !closed(screening)
      film      <- text(screening \ "film").toSeq if catalogue.contains(film)
      day       <- text(screening \ "d").flatMap(d => TimeValue.of(LocalDate.parse(d))).toSeq if ScrapeHorizon.includes(today)(day)
      time      <- text(screening \ "t").flatMap(t => TimeValue.of(LocalTime.parse(t))).toSeq
    } yield Slot(film, day.atTime(time), text(screening \ "link").map(base + _),
                 text(screening \ "st").flatMap(code => types.get(code)).flatMap(kind => text(kind \ "title")).toList, text(screening \ "sn").map(screen => s"Screen $screen"))
    SlotsToMovies.fold(slots, _.film, _.showtime)((id, _, showtimes) => movie(catalogue(id), base, showtimes, cinema))
  }

  private def closed(screening: JsValue): Boolean = text(screening \ "message").exists(_.startsWith("Ticket sales have closed"))

  private def movie(film: JsValue, base: String, showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie =
    CinemaMovie(
      movie      = Movie(
        title                 = text(film \ "title").getOrElse(""),
        releaseYearUpperBound = text(film \ "premiere").flatMap(date => TimeValue.of(LocalDate.parse(date).getYear))),
      cinema     = cinema,
      posterUrl  = text(film \ "image").map(path => if (path.startsWith("http")) path else base + path),
      filmUrl    = text(film \ "link").map(base + _),
      synopsis   = text(film \ "short_synopsis"),
      director   = text(film \ "director").toSeq.flatMap(_.split(",| and ").toSeq).map(_.trim).filter(_.nonEmpty),
      showtimes  = showtimes,
      trailerUrl = text(film \ "trailer"),
      ageRating  = text(film \ "rating").flatMap(AgeRating.normalize))

  private def text(path: JsLookupResult): Option[String] = path.asOpt[String].map(_.trim).filter(_.nonEmpty)
}
