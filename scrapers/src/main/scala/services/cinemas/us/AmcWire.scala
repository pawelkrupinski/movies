package services.cinemas.us

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, lenientObject, lenientSeq, lenientSeqAt, lenientSeqOrEmpty, trimmedText}

/** The wire shapes of AMC's GraphQL `viewer.user.movies(theatreSlug:, date:)` answer, as the site sends them. Every
 *  field the parser tolerates the absence of is an `Option` or an empty list; the mapping to domain values is
 *  [[AmcParser]]'s. */
object AmcWire {

  /** The answer's `data.viewer.user.movies.items`; a body without that array is a failed read. */
  final case class Day(items: Seq[Item])

  /** One film with the theatres showing it. */
  final case class Item(movie: Option[Movie], theatres: Seq[Theatre])

  final case class Movie(name: Option[String], slug: Option[String], runTime: Option[Int], genre: Option[String], synopsis: Option[String],
                         starringActors: Option[String], directors: Option[String], mpaaRating: Option[String], posterUrl: Option[String])

  final case class Theatre(formats: Seq[Format])

  /** One format of a theatre: its label attributes and its screenings (`groups.edges[].node.showtimes.edges[].node`). */
  final case class Format(labels: Seq[String], showtimes: Seq[Showtime])

  final case class Showtime(showtimeId: Option[AmcShowtimeId], auditorium: Option[Int], showDateTimeUtc: Option[String], utcOffset: Option[String])

  private given Reads[Showtime] = (
    lenient[Long]("showtimeId").map(_.map(AmcShowtimeId(_))) and lenient[Int]("auditorium") and lenient[String]("showDateTimeUtc") and lenient[String]("utcOffset")
  )(Showtime.apply)

  private val edgeShowtime: Reads[Option[Showtime]] = lenientObject[Showtime]("node")

  private val showtimesOfGroup: Reads[Seq[Showtime]] =
    lenientSeqAt[Option[Showtime]](__ \ "node" \ "showtimes" \ "edges")(using edgeShowtime).map(_.flatten)

  private given Reads[Format] = (
    lenientSeqAt[Option[String]](__ \ "attributes")(using trimmedText("name")).map(_.flatten) and
      lenientSeqAt[Seq[Showtime]](__ \ "groups" \ "edges")(using showtimesOfGroup).map(_.flatten)
  )(Format.apply)

  private given Reads[Theatre] = lenientSeqAt[Format](__ \ "formats" \ "items").map(Theatre(_))

  private given Reads[Movie] = (
    trimmedText("name") and lenient[String]("slug") and lenient[Int]("runTime") and lenient[String]("genre") and trimmedText("synopsis") and
      lenient[String]("starringActors") and lenient[String]("directors") and trimmedText("mpaaRating") and
      lenientObject[PosterUrl]("preferredPoster").map(_.flatMap(_.url))
  )(Movie.apply)

  private final case class PosterUrl(url: Option[String])
  private given Reads[PosterUrl] = lenient[String]("url").map(PosterUrl(_))

  private given Reads[Item] = (lenientObject[Movie]("movie") and lenientSeqOrEmpty[Theatre]("theatres"))(Item.apply)

  given Reads[Day] = (__ \ "data" \ "viewer" \ "user" \ "movies" \ "items").read(using lenientSeq[Item]).map(Day(_))
}
