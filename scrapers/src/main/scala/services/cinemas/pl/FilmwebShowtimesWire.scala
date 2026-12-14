package services.cinemas.pl

import _root_.tools.WireReads.{lenient, trimmedText}
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The wire shapes of Filmweb's showtimes API (`/cinema/<id>/seances`, `/title/<id>/info`, `/cinema/<id>/info`), as it
 *  sends them: every field is optional (an absent, null or mistyped one reads as `None`). The mapping to screenings
 *  is [[FilmwebShowtimesClient]]'s. */
object FilmwebShowtimesWire {

  /** One seance: a film's day and its `hours`; `orderLinks` maps each hour to a booking link (`None` unless every value is a string). */
  final case class Seance(film: Option[Int], date: Option[String], hours: Option[String], orderLinks: Option[Map[String, String]],
                          title: Option[String], threeD: Boolean, subtitles: Option[String], dubbing: Option[String], lektor: Option[String])

  /** A `/title/<id>/info` body. */
  final case class TitleInfo(title: Option[String], originalTitle: Option[String], year: Option[Int], posterPath: Option[String])

  /** A `/cinema/<id>/info` body. */
  final case class CinemaInfo(name: Option[String], city: Option[String], street: Option[String], lat: Option[Double], lon: Option[Double])

  private given Reads[Seance] =
    (lenient[Int]("film") and lenient[String]("date") and lenient[String]("hours") and lenient[Map[String, String]]("orderLinks") and
      trimmedText("title") and lenient[Boolean]("3D").map(_.contains(true)) and lenient[String]("subtitles") and
      lenient[String]("dubbing") and lenient[String]("lektor"))(Seance.apply)

  /** A seances body: an array, each element read on its own; not an array fails. */
  val seancesReads: Reads[Seq[Seance]] = _root_.tools.WireReads.lenientSeq[Seance]

  given Reads[TitleInfo] =
    (lenient[String]("title") and trimmedText("originalTitle") and lenient[Int]("year") and lenient[String]("posterPath"))(TitleInfo.apply)

  given Reads[CinemaInfo] =
    (trimmedText("name") and trimmedText("city") and trimmedText("street") and lenient[Double]("lat") and lenient[Double]("lon"))(CinemaInfo.apply)
}
