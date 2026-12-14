package services.lookupfill

import _root_.tools.WireReads.{lenient, lenientObject, lenientSeqField, present, presentAll}
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** A TMDB `/movie/{id}` or `/person/{id}/movie_credits` body as [[TmdbNormalizer.minimal]] cuts it down: every field optional (an
 *  absent, null or mistyped one is unknown, see [[tools.WireReads]]), and a body that is no object holds none of them. */
object TmdbMinimalWire {

  /** The fields a cut-down record keeps as they stand, whatever their type. */
  val Kept: Seq[String] = Seq("title", "original_title", "original_language", "runtime", "imdb_id", "origin_country", "tagline")

  /** One production country: its ISO code. */
  final case class Country(iso: Option[String])
  /** One alternative title. */
  final case class AlternativeTitle(title: Option[String])
  /** `alternative_titles`: its titles, `None` unless an array. */
  final case class Alternatives(titles: Option[Seq[AlternativeTitle]])
  /** One crew member: the job and the name. */
  final case class Crew(job: Option[String], name: Option[String])
  /** A `credits` block's crew, `None` unless an array. */
  final case class Credits(crew: Option[Seq[Crew]])
  /** One genre: its id. */
  final case class Genre(id: Option[Int])

  /** The body. `credits` and `release_dates` stay whole: the readers of the record's own shapes take them as they stand. */
  final case class Body(kept: Seq[(String, JsValue)], releaseDate: Option[String], popularity: Option[Double], countries: Option[Seq[Country]],
                        alternatives: Option[Alternatives], credits: Option[JsValue], crew: Option[Seq[Crew]], releaseDates: Option[JsValue],
                        genres: Option[Seq[Genre]], overview: Option[String])

  given Reads[Country]          = lenient[String]("iso_3166_1").map(Country.apply)
  given Reads[AlternativeTitle] = lenient[String]("title").map(AlternativeTitle.apply)
  given Reads[Alternatives]     = lenientSeqField[AlternativeTitle]("titles").map(Alternatives.apply)
  given Reads[Crew]             = (lenient[String]("job") and lenient[String]("name"))(Crew.apply)
  given Reads[Credits]          = lenientSeqField[Crew]("crew").map(Credits.apply)
  given Reads[Genre]            = lenient[Int]("id").map(Genre.apply)

  /** A body that is no object holds no field. */
  private def objectsOnly[A](reads: Reads[A], none: A): Reads[A] = Reads {
    case obj: JsObject => reads.reads(obj)
    case _             => JsSuccess(none)
  }

  private val ofObject: Reads[Body] =
    (presentAll(Kept) and lenient[String]("release_date") and lenient[Double]("popularity") and lenientSeqField[Country]("production_countries") and
      lenientObject[Alternatives]("alternative_titles") and present("credits") and lenientSeqField[Crew]("crew") and present("release_dates") and
      lenientSeqField[Genre]("genres") and lenient[String]("overview"))(Body.apply)

  given Reads[Body] = objectsOnly(ofObject, Body(Nil, None, None, None, None, None, None, None, None, None))
}
