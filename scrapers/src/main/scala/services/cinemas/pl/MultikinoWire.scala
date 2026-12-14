package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{commaItems, firstOf, items, lenient, lenientAt, names}

/** The wire shape of Multikino's films answer (the Vue platform's, `result[]`), as the site sends it. A film without a title
 *  or a group without a session list is a changed API, not a quiet venue, so those fail the decode as they failed the old
 *  reader; every other field is an `Option` or an empty list. The mapping to domain values is [[MultikinoParser]]'s. */
object MultikinoWire {

  /** One film. `multikinoCode` (the JSON `filmId`) is Multikino's own code, `movieXchangeCode` the MovieXchange one; `certificate` the rating label. */
  final case class Film(filmTitle: String, multikinoCode: Option[String], movieXchangeCode: Option[String], showingGroups: Seq[ShowingGroup],
                        posterImageSrc: Option[String], filmUrl: Option[String], synopsisShort: Option[String], cast: Seq[String],
                        director: Seq[String], runningTime: Option[Int], releaseDate: Option[String], originalTitle: Option[String],
                        genres: Seq[String], firstTrailer: Option[String], certificate: Option[String])

  final case class ShowingGroup(sessions: Seq[Session])

  final case class Session(startTime: Option[String], bookingUrl: Option[String], screenName: Option[String], attributes: Seq[Option[String]])

  private final case class Attribute(name: Option[String])

  private given Reads[Attribute] = lenient[String]("name").map(Attribute(_))

  private given Reads[Session] = (lenient[String]("startTime") and lenient[String]("bookingUrl") and lenient[String]("screenName") and
    items[Attribute]("attributes").map(_.map(_.name)))(Session.apply)

  /** A JSON array's elements all decoded as `A` (one that is none fails the whole array); a value of another type reads as no elements. */
  private def arrayOrNone[A: Reads]: Reads[Seq[A]] =
    Reads.JsArrayReads.map(Option(_)).orElse(Reads.pure(None)).flatMap(_.fold(Reads.pure(Nil))(_ => Reads.seq[A]))

  private given Reads[ShowingGroup] = (__ \ "sessions").read(using Reads.JsArrayReads.andThen(Reads.seq[Session])).map(ShowingGroup(_))

  private given Reads[Film] = (
    (__ \ "filmTitle").read[String] and lenient[String]("filmId") and lenient[String]("movieXchangeCode") and
      (__ \ "showingGroups").readNullable(using arrayOrNone[ShowingGroup]).map(_.getOrElse(Nil)) and lenient[String]("posterImageSrc") and
      lenient[String]("filmUrl") and lenient[String]("synopsisShort") and commaItems("cast") and commaItems("director") and
      lenient[Int]("runningTime") and lenient[String]("releaseDate") and lenient[String]("originalTitle") and names("genres") and
      firstOf[String]("trailers").map(_.filter(_.nonEmpty)) and lenientAt[String](__ \ "certificate" \ "name")
  )(Film.apply)

  /** `result`: every entry must decode as a film, and the field must be an array. */
  val filmsReads: Reads[Seq[Film]] = (__ \ "result").read(using Reads.JsArrayReads.andThen(Reads.seq[Film]))
}
