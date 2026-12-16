package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.SiteFilmId
import _root_.tools.WireReads.{entries, lenient, lenientSeqOrEmpty, trimmedText}

/** The wire shapes of a Kino Digital venue's three answers (its films, its sessions, the CMS config). Every field is optional and every element decodes whatever its JSON type
 *  (a value that is no object has no fields), so only a body of the wrong top-level shape fails. The mapping is [[KinoDigitalParser]]'s. */
object KinoDigitalWire {

  /** A person of a film: the role and the name's parts. */
  final case class Person(role: Option[String], firstName: Option[String], lastName: Option[String])

  /** A film of the catalogue, by its `Id`. */
  final case class Film(filmId: Option[SiteFilmId], title: Option[String], durationMinutes: Option[Int], genre: Option[String], openingDate: Option[String], posterUrl: Option[String],
                        synopsis: Option[String], trailerUrl: Option[String], rating: Option[String], people: Seq[Person])

  /** A session: its status, the channels it sells through, its format, start, film (by the film's `Id`), number, screen and audio language. */
  final case class Session(status: Option[String], salesVia: Option[Seq[String]], format: Option[String], start: Option[String], filmId: Option[SiteFilmId], number: Option[Long],
                           screenNumber: Option[Int], audioLanguage: Option[String])

  /** An entry of the CMS config's `resources`: its name and its text value. */
  final case class Resource(entry: Option[String], value: Option[String])

  /** The CMS config: its resources, which the answer must hold as an array. */
  final case class Config(resources: Seq[Resource])

  /** The `veeziSiteTokens` value: a JSON object of each Kino town's token, in the answer's order (an entry whose token is no string dropped). */
  final case class SiteTokens(byTown: Seq[(String, String)])

  given Reads[SiteTokens] = entries[String].map(SiteTokens(_))

  given Reads[Person] = (trimmedText("Role") and trimmedText("FirstName") and trimmedText("LastName"))(Person.apply)

  given Reads[Film] =
    (trimmedText("Id").map(_.map(SiteFilmId(_))) and trimmedText("Title") and lenient[Int]("Duration") and trimmedText("Genre") and trimmedText("OpeningDate") and trimmedText("FilmPosterUrl") and
      trimmedText("Synopsis") and trimmedText("FilmTrailerUrl") and trimmedText("Rating") and lenientSeqOrEmpty[Person]("People"))(Film.apply)

  given Reads[Session] =
    (trimmedText("Status") and lenient[Seq[String]]("SalesVia") and trimmedText("FilmFormat") and trimmedText("PreShowStartTime") and trimmedText("FilmId").map(_.map(SiteFilmId(_))) and
      lenient[Long]("Id") and lenient[Int]("ScreenId") and trimmedText("AudioLanguage"))(Session.apply)

  given Reads[Resource] = (lenient[String]("entry") and lenient[String]("value"))(Resource.apply)

  given Reads[Config] = (__ \ "resources").read[Seq[Resource]].map(Config(_))
}
