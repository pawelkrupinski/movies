package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.WireReads.{lenient, lenientAt, lenientSeqField, trimmedText}

/** The wire shapes of the tribe-events REST answer of the JOK site. The mapping to screenings is `KinoJOKClient`'s. */
object KinoJOKWire {

  /** The answer: its events (a malformed one dropped on its own). */
  final case class Answer(events: Seq[Event])

  /** One event: a run, `startDate` / `endDate` ("yyyy-MM-dd HH:mm:ss") spanning its days; the title and description are trimmed, blank reading as absent. */
  final case class Event(title: Option[String], description: Option[String], url: Option[String], startDate: Option[String],
                         endDate: Option[String], imageUrl: Option[String])

  private given Reads[Event] = (
    trimmedText("title") and trimmedText("description") and lenient[String]("url") and lenient[String]("start_date") and
      lenient[String]("end_date") and lenientAt[String](__ \ "image" \ "url")
  )(Event.apply)

  given Reads[Answer] = lenientSeqField[Event]("events").map(events => Answer(events.getOrElse(Seq.empty)))
}
