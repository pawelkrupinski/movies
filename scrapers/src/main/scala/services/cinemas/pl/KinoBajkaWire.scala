package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.WireReads.{lenient, lenientAt, lenientSeq, lenientSeqField}

/** The wire shapes of the `data-dane` JSON blob of Kino Bajka's repertoire page. The mapping to screenings is `KinoBajkaClient`'s. */
object KinoBajkaWire {

  /** The blob: the booking host `buy` and the days (`dni`, in the order the site wrote them) with their films. */
  final case class Blob(buy: Option[String], days: Seq[Day])

  /** One day: its ISO `YYYY-MM-DD` key and the films shown. */
  final case class Day(date: String, films: Seq[Film])

  /** One film of a day: `t` title, `u` page URL, `p` poster, `m` caption, `w` age (a string), `s` showtimes. */
  final case class Film(title: Option[String], url: Option[String], poster: Option[String], caption: Option[String],
                        age: Option[String], showtimes: Seq[Showing])

  /** One showtime: `g`, its `HH:MM`. */
  final case class Showing(time: Option[String])

  private given Reads[Showing] = lenient[String]("g").map(Showing(_))

  private given Reads[Film] = (
    lenient[String]("t") and lenient[String]("u") and lenient[String]("p") and lenient[String]("m") and lenient[String]("w") and
      lenientSeqField[Showing]("s").map(_.getOrElse(Seq.empty))
  )(Film.apply)

  /** The `dni` object as its days in the site's order; a day whose value is not a film list has none. */
  private def daysReads: Reads[Seq[Day]] =
    Reads.JsObjectReads.map(_.fields.toSeq.map { (date, films) => Day(date, films.asOpt[Seq[Film]](using lenientSeq[Film]).getOrElse(Seq.empty)) })

  given Reads[Blob] = (lenient[String]("buy") and lenientAt[Seq[Day]](__ \ "dni")(using daysReads).map(_.getOrElse(Seq.empty)))(Blob.apply)
}
