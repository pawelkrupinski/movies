package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.{SiteFilmId, SiteScreeningId}
import _root_.tools.WireReads.{allOrEmpty, lenient, lenientSeqOrEmpty, trimmedText}

/** The wire shapes of Picturehouse's chain-wide schedule answer: the `response` verdict and the films, each with its sessions. Every field is optional and every element decodes
 *  whatever its JSON type (a value that is no object has no fields). The mapping is [[PicturehouseParser]]'s. */
object PicturehouseWire {

  /** A session: its cinema, id, local date-time text, room and attribute names (empty when the list holds one that is no string). */
  final case class Session(cinemaId: Option[PicturehouseCinemaId], sessionId: Option[SiteScreeningId], showtime: Option[String], screenName: Option[String], attributes: Seq[String])

  /** A film: its id, trimmed non-blank title, poster, trailer and sessions. */
  final case class Film(filmId: Option[SiteFilmId], title: Option[String], posterUrl: Option[String], trailerUrl: Option[String], sessions: Seq[Session])

  /** The answer: `response` ("success" for a schedule) and the films. */
  final case class Schedule(response: Option[String], films: Seq[Film])

  given Reads[Session] =
    (lenient[String]("CinemaId").map(_.map(PicturehouseCinemaId(_))) and lenient[String]("SessionId").map(_.map(SiteScreeningId(_))) and lenient[String]("Showtime") and
      trimmedText("ScreenName") and allOrEmpty[String]("SessionAttributesNames"))(Session.apply)

  given Reads[Film] =
    (lenient[String]("ScheduledFilmId").map(_.map(SiteFilmId(_))) and trimmedText("Title") and trimmedText("image_url") and trimmedText("TrailerUrl") and lenientSeqOrEmpty[Session]("show_times"))(Film.apply)

  given Reads[Schedule] = (lenient[String]("response") and lenientSeqOrEmpty[Film]("movies"))(Schedule.apply)
}
