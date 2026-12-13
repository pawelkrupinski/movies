package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.WireReads.{lenient, lenientAt, lenientSeq, trimmedText}

/** The wire shapes of KinoGram's GraphQL `getScreeningList` answer. The mapping to films is `KinoGramClient`'s. */
object KinoGramWire {

  /** The answer: its screenings (a malformed one dropped on its own); absent `data.getScreeningList` is none. */
  final case class Answer(screenings: Seq[Screening])

  final case class Screening(id: Option[String], screeningTimeFrom: Option[String], screenName: Option[String], movie: Movie)

  /** The film inline in a screening; `poster` and `trailer` are the first of `posters` / `trailers`, `genres` the names of its objects. */
  final case class Movie(id: Option[String], title: Option[String], duration: Option[Int], yearOfProduction: Option[String],
                         originalTitle: Option[String], country: Option[String], director: Option[String],
                         description: Option[String], genres: Seq[String], poster: Option[String], trailer: Option[String])

  private final case class Genre(name: Option[String])

  private given Reads[Genre] = lenient[String]("name").map(Genre(_))

  private given Reads[Movie] = (
    lenient[String]("id") and lenient[String]("title") and lenient[Int]("duration") and lenient[String]("yearOfProduction") and
      lenient[String]("originalTitle") and trimmedText("country") and trimmedText("director") and lenient[String]("description") and
      lenientAt[Seq[Genre]](__ \ "genres")(using lenientSeq[Genre]).map(_.toSeq.flatten.flatMap(_.name).filter(_.nonEmpty)) and
      lenientAt[String](__ \ "posters" \ 0) and lenientAt[String](__ \ "trailers" \ 0)
  )(Movie.apply)

  private val NoMovie = Movie(None, None, None, None, None, None, None, None, Seq.empty, None, None)

  private given Reads[Screening] = (
    lenient[String]("id") and lenient[String]("screeningTimeFrom") and lenientAt[String](__ \ "screen" \ "name") and
      (__ \ "movie").read[Movie].orElse(Reads.pure(NoMovie))
  )(Screening.apply)

  given Reads[Answer] =
    lenientAt[Seq[Screening]](__ \ "data" \ "getScreeningList")(using lenientSeq[Screening]).map(screenings => Answer(screenings.getOrElse(Seq.empty)))
}
