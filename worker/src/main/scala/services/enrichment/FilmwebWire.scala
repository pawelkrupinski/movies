package services.enrichment

import _root_.tools.WireReads.{lenient, lenientSeqField}
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The shapes of Filmweb's JSON API answers, as the wire sends them: every field optional (an absent, null or mistyped
 *  one is unknown, see [[tools.WireReads]]). [[FilmwebClient]] maps them to its values. */
object FilmwebWire {

  /** One `searchHits` entry: its `type` ("film", "serial", …) and numeric `id`. */
  final case class Hit(kind: Option[String], id: Option[Int])
  /** `live/search`: `searchHits` is `None` unless it is an array. */
  final case class Search(searchHits: Option[Seq[Hit]])
  /** `film/{id}/info`: the Polish title, the original title (a string here) and the year. */
  final case class Info(title: Option[String], originalTitle: Option[String], year: Option[Int])
  /** A person (`name`), a country (`code`) or a text holder (`text`, `title`, `synopsis`) of a preview. */
  final case class Person(name: Option[String])
  final case class Genre(name: Option[Label])
  final case class Label(text: Option[String])
  final case class Country(code: Option[String])
  final case class OriginalTitle(title: Option[String])
  final case class Plot(synopsis: Option[String])
  /** `film/{id}/preview`. */
  final case class Preview(directors: Seq[Person], genres: Seq[Genre], plot: Option[Plot], duration: Option[Int], countries: Seq[Country],
                           originalTitle: Option[OriginalTitle], year: Option[Int], entityName: Option[String])
  /** `film/{id}/rating`. */
  final case class Rating(rate: Option[Double])

  given Reads[Hit]    = (lenient[String]("type") and lenient[Int]("id"))(Hit.apply)
  given Reads[Search] = lenientSeqField[Hit]("searchHits").map(Search.apply)
  given Reads[Info]   = (lenient[String]("title") and lenient[String]("originalTitle") and lenient[Int]("year"))(Info.apply)
  given Reads[Person] = lenient[String]("name").map(Person.apply)
  given Reads[Label]  = lenient[String]("text").map(Label.apply)
  given Reads[Genre]  = lenient[Label]("name").map(Genre.apply)
  given Reads[Country] = lenient[String]("code").map(Country.apply)
  given Reads[OriginalTitle] = lenient[String]("title").map(OriginalTitle.apply)
  given Reads[Plot]   = lenient[String]("synopsis").map(Plot.apply)
  given Reads[Preview] = (lenientSeqField[Person]("directors").map(_.getOrElse(Nil)) and lenientSeqField[Genre]("genres").map(_.getOrElse(Nil)) and
    lenient[Plot]("plot") and lenient[Int]("duration") and lenientSeqField[Country]("countries").map(_.getOrElse(Nil)) and
    lenient[OriginalTitle]("originalTitle") and lenient[Int]("year") and lenient[String]("entityName"))(Preview.apply)
  given Reads[Rating] = lenient[Double]("rate").map(Rating.apply)
}
