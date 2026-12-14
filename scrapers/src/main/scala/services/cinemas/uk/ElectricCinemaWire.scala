package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{entriesOrEmpty, trimmedText}

/** The wire shapes of Electric Cinema's one data file (`data/data.json`): the films, the screenings of both venues and the names of the special-screening codes.
 *  Every field is an optional trimmed text and every entry decodes whatever its JSON type (a value that is no object has no fields). The mapping is [[ElectricCinemaParser]]'s. */
object ElectricCinemaWire {

  final case class Film(title: Option[String], image: Option[String], link: Option[String], premiere: Option[String], shortSynopsis: Option[String],
                        director: Option[String], trailer: Option[String], rating: Option[String])

  final case class Screening(cinema: Option[String], film: Option[String], day: Option[String], time: Option[String], link: Option[String],
                             specialCode: Option[String], screen: Option[String], message: Option[String])

  /** A special-screening type, named by its code. */
  final case class ScreeningType(title: Option[String])

  /** The file: the films by their key, the screenings in the file's order and the special-screening types by code. */
  final case class Data(films: Seq[(String, Film)], screenings: Seq[Screening], types: Seq[(String, ScreeningType)])

  given Reads[Film] =
    (trimmedText("title") and trimmedText("image") and trimmedText("link") and trimmedText("premiere") and trimmedText("short_synopsis") and
      trimmedText("director") and trimmedText("trailer") and trimmedText("rating"))(Film.apply)

  given Reads[Screening] =
    (trimmedText("cinema") and trimmedText("film") and trimmedText("d") and trimmedText("t") and trimmedText("link") and trimmedText("st") and
      trimmedText("sn") and trimmedText("message"))(Screening.apply)

  given Reads[ScreeningType] = trimmedText("title").map(ScreeningType(_))

  given Reads[Data] =
    (entriesOrEmpty[Film]("films") and entriesOrEmpty[Screening]("screenings").map(_.map(_._2)) and entriesOrEmpty[ScreeningType]("screeningTypes"))(Data.apply)
}
