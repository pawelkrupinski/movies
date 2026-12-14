package services.cinemas.pl

import play.api.libs.json.*
import services.cinemas.common.WireReads.lenient

/** The wire shape of Filmweb's showtimes reply (`/api/v1/showtimes/cinema/<id>`, `/city/<id>`): the programme's films
 *  by Filmweb film id. The mapping to showings is [[FilmwebProgrammes]]'s. */
object FilmwebProgrammesWire {

  /** A film's days as the reply spells them (`"2026-10-07"`); `None` when the value is no list of strings. */
  final case class Days(dates: Option[Seq[String]])

  /** The reply: each film's days under `filmDates`; empty when the reply has none. */
  final case class Programme(filmDates: Map[String, Days])

  private given Reads[Days] = Reads.seq[String].map(dates => Days(Some(dates))).orElse(Reads.pure(Days(None)))

  given Reads[Programme] = lenient[Map[String, Days]]("filmDates").map(films => Programme(films.getOrElse(Map.empty)))
}
