package services.cinemas.us

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.JsonText
import _root_.tools.WireReads.{lenient, lenientSeqField, lenientSeqOrEmpty, trimmedText}
import services.cinemas.common.ScraperParse

import java.time.{LocalDate, LocalDateTime}

/** The wire shapes of Regal's `getShowtimes` and `Movies` APIs, as the site sends them (its ISO timestamps read as local dates and date-times). Every field the parser tolerates
 *  the absence of is an `Option` or an empty list; the mapping to domain values is [[RegalParser]]'s. */
object RegalWire {

  /** `datesWithShows`: the dates with a programme, `None` when the body holds no such array (a failed read). */
  final case class Dates(datesWithShows: Option[Seq[LocalDate]])

  /** `shows`: one entry per requested theatre with a programme that date, `None` when the body holds no such array (a failed read). */
  final case class Day(shows: Option[Seq[Show]])

  final case class Show(theatreCode: Option[String], films: Seq[Film])

  final case class Film(title: Option[String], masterMovieCode: Option[String], performances: Seq[Performance])

  /** `Auditorium` is a number on most rows and a string on some: already rendered as the screen label. */
  final case class Performance(calendarShowTime: Option[LocalDateTime], auditorium: Option[String], attributes: Seq[String])

  /** One film's `/api/Movies` answer. */
  final case class Detail(longDescription: Option[String], description: Option[String], actors: Seq[String], directors: Seq[String],
                          duration: Option[Int], genrePrimary: Option[String], genreSecondary: Option[String], graphicUrl: Option[String],
                          trailerUrl: Option[String], rating: Option[String])

  private val strings: String => Reads[Seq[String]] = name => lenient[Seq[String]](name).map(_.getOrElse(Nil))

  private val auditoriumLabel: Reads[Option[String]] =
    Reads.JsNumberReads.map(n => Option(n.value.toBigInt.toString))
      .orElse(Reads.StringReads.map(s => Some(s.trim).filter(_.nonEmpty)))
      .orElse(Reads.pure(None))

  private given Reads[Performance] = (
    lenient[String]("CalendarShowTime").map(_.flatMap(ScraperParse.isoDateTime)) and (__ \ "Auditorium").readNullable(using auditoriumLabel).map(_.flatten).orElse(Reads.pure(None)) and
      strings("PerformanceAttributes")
  )(Performance.apply)

  private given Reads[Film] = (trimmedText("Title") and trimmedText("MasterMovieCode") and lenientSeqOrEmpty[Performance]("Performances"))(Film.apply)

  private given Reads[Show] = (lenient[String]("TheatreCode") and lenientSeqOrEmpty[Film]("Film"))(Show.apply)

  given Reads[Dates] = lenientSeqField[String]("datesWithShows").map(dates => Dates(dates.map(_.flatMap(ScraperParse.isoDay))))

  given Reads[Day] = lenientSeqField[Show]("shows").map(Day(_))

  private val detailFields: Reads[Detail] = (
    trimmedText("LongDescription") and trimmedText("Description") and strings("Actors") and strings("Directors") and lenient[Int]("Duration") and
      trimmedText("GenrePrimary") and trimmedText("GenreSecondary") and trimmedText("GraphicUrl") and trimmedText("TrailerUrl") and trimmedText("Rating")
  )(Detail.apply)

  /** The answer is one object, or an array whose first element is that object. */
  val detailReads: Reads[Detail] =
    Reads.JsArrayReads.map(array => array.value.headOption.getOrElse(JsNull)).orElse(Reads.JsValueReads).andThen(detailFields)

  /** The body decoded as `A`; a body that is not JSON is no answer and throws. */
  def decode[A: Reads](json: String): A =
    JsonText.parsed(json).getOrElse(throw new IllegalStateException("Regal getShowtimes returned a body that is not JSON")).as[A]
}
