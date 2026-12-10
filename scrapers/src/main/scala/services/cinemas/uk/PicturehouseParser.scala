package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import models.*
import play.api.libs.json.*
import services.cinemas.common.{ScrapeHorizon, SiteFilmId, SiteScreeningId}
import tools.TimeValue

/**
 * Pure parser for Picturehouse's one chain-wide schedule, `POST /api/scheduled-movies-ajax` (no parameters): every
 * film on at any Picturehouse cinema, each with its sessions across the cinemas that show it. A session names its
 * cinema (`CinemaId`, the zero-padded Vista id `data/uk/roster.json` carries) — so one answer feeds every venue, which
 * [[PicturehouseSchedule]] fetches once for all of them and [[moviesAt]] cuts per cinema.
 */
object PicturehouseParser {

  /** One film of the schedule, its sessions at every cinema showing it. */
  final case class ScheduledFilm(
    id:         SiteFilmId,
    title:      String,
    posterUrl:  Option[String],
    trailerUrl: Option[String],
    sessions:   Seq[Session]
  )

  /** One screening, at the cinema `cinemaId`. */
  final case class Session(cinemaId: PicturehouseCinemaId, id: SiteScreeningId, dateTime: LocalDateTime, room: Option[String], format: List[String])

  /** Where a session is booked: the site's own checkout, by cinema and session. */
  def bookingUrl(session: Session): String =
    s"${PicturehouseClient.Domain}/api/movies/checkout/${session.cinemaId}/${session.id}"

  /** The schedule's films. A body whose `response` is not `success` is no schedule: it throws, so the scrape fails
   *  and keeps the last listing rather than reading as "nothing is on anywhere". */
  def parse(json: String): Seq[ScheduledFilm] = {
    val root = Json.parse(json)
    require((root \ "response").asOpt[String].contains("success"), s"Picturehouse answered ${(root \ "response").asOpt[String]}")
    (root \ "movies").asOpt[Seq[JsValue]].getOrElse(Seq.empty).flatMap(film)
  }

  /** The films `cinemaId` shows from `today` on, as the cinema's own listing: its sessions only, a film left with
   *  none dropped, sessions time-ordered. A cinema the schedule does not name has an empty listing. */
  def moviesAt(films: Seq[ScheduledFilm], cinemaId: PicturehouseCinemaId, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] =
    films.flatMap { film =>
      val showtimes = film.sessions.filter(s => s.cinemaId == cinemaId && ScrapeHorizon.includes(today)(s.dateTime.toLocalDate))
        .sortBy(_.dateTime).map(showtime)
      if (showtimes.isEmpty) None
      else Some(CinemaMovie(
        movie       = Movie(title = film.title),
        cinema      = cinema,
        posterUrl   = film.posterUrl,
        showtimes   = showtimes,
        externalIds = Map("picturehouse" -> film.id.value),
        trailerUrl  = film.trailerUrl,
        filmUrl     = Some(PicturehouseClient.filmUrl(film.id))
      ))
    }

  private def showtime(session: Session): Showtime =
    Showtime(dateTime = session.dateTime, bookingUrl = Some(bookingUrl(session)), room = session.room, format = session.format)

  private def film(json: JsValue): Option[ScheduledFilm] =
    for {
      id    <- (json \ "ScheduledFilmId").asOpt[String]
      title <- (json \ "Title").asOpt[String].map(_.trim).filter(_.nonEmpty)
    } yield ScheduledFilm(
      id         = SiteFilmId(id),
      title      = title,
      posterUrl  = nonEmpty(json \ "image_url"),
      trailerUrl = nonEmpty(json \ "TrailerUrl"),
      sessions   = (json \ "show_times").asOpt[Seq[JsValue]].getOrElse(Seq.empty).flatMap(session)
    )

  private def session(json: JsValue): Option[Session] =
    for {
      cinemaId <- (json \ "CinemaId").asOpt[String]
      id       <- (json \ "SessionId").asOpt[String]
      when     <- (json \ "Showtime").asOpt[String].flatMap(s => TimeValue.of(LocalDateTime.parse(s)))
    } yield Session(PicturehouseCinemaId(cinemaId), SiteScreeningId(id), when, nonEmpty(json \ "ScreenName"), formatOf((json \ "SessionAttributesNames").asOpt[Seq[String]].getOrElse(Seq.empty)))

  private def nonEmpty(path: JsLookupResult): Option[String] = path.asOpt[String].map(_.trim).filter(_.nonEmpty)

  /** A session's attribute names (the site cuts them to ten characters: "Audio D", "Sub Cinema") as the format tags
   *  we show. Programme strands ("Kids' Club", "Discover") and promotions are not formats and are dropped. */
  def formatOf(attributes: Seq[String]): List[String] =
    attributes.flatMap(FormatTags.get).distinct.toList

  private val FormatTags: Map[String, String] = Map(
    "2D" -> "2D", "3D" -> "3D", "Laser" -> "Laser", "70mm" -> "70mm", "35mm" -> "35mm",
    "Audio D" -> "Audio Described", "Sub Cinema" -> "Subtitled", "HOHSub" -> "Subtitled"
  )
}
