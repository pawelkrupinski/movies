package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, trimmedText}

/** The wire shapes of the `var Events = {…}` literal a Savoy Systems What's On page assigns: the events, each with its credits fields and its performances.
 *  Every field is optional raw text (the mapping, [[SavoyClient]], unescapes it); an event and a performance are JSON objects. */
object SavoyWire {

  /** A performance: its day (`StartDate`), time (`StartTime`), booking path, room (trimmed, non-blank) and subtitle flag (`SU`, "Y" when subtitled). */
  final case class Performance(startDate: Option[String], startTime: Option[String], url: Option[String], room: Option[String], subtitled: Option[String])

  /** An event: its title, the venue's own filing (trimmed), the film's facts, and its performances (empty when `Performances` is no array of objects). */
  final case class Event(title: Option[String], typeDescription: Option[String], runningTime: Option[Int], id: Option[Long], director: Option[String], year: Option[String], cast: Option[String],
                         country: Option[String], genre: Option[String], imageUrl: Option[String], url: Option[String], synopsis: Option[String], rating: Option[String], performances: Seq[Performance])

  /** The literal: its `Events`, none when it is no array of objects. */
  final case class Programme(events: Option[Seq[Event]])

  given Reads[Performance] = Reads.JsObjectReads.andThen(
    (lenient[String]("StartDate") and lenient[String]("StartTime") and lenient[String]("URL") and trimmedText("AuditoriumName") and lenient[String]("SU"))(Performance.apply))

  given Reads[Event] = Reads.JsObjectReads.andThen(
    (lenient[String]("Title") and trimmedText("TypeDescription") and lenient[Int]("RunningTime") and lenient[Long]("ID") and lenient[String]("Director") and lenient[String]("Year") and lenient[String]("Cast") and
      lenient[String]("Country") and lenient[String]("Genre") and lenient[String]("ImageURL") and lenient[String]("URL") and lenient[String]("Synopsis") and lenient[String]("Rating") and
      lenient[Seq[Performance]]("Performances").map(_.getOrElse(Nil)))(Event.apply))

  given Reads[Programme] = lenient[Seq[Event]]("Events").map(Programme(_))
}
