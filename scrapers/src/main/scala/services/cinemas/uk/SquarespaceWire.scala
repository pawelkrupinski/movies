package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{allOrEmpty, lenient, trimmedText}

/** The wire shapes of a Squarespace events collection (`?format=json`): its `upcoming` events, each with a title, a start in epoch milliseconds, tags, a page body, page, poster and excerpt.
 *  Every field is optional (the texts trimmed and non-blank) and an event is a JSON object. The mapping is [[SquarespaceCinemaParser]]'s. */
object SquarespaceWire {

  /** An event: `tags` is empty when the list holds a value that is no string. */
  final case class Event(title: Option[String], startDate: Option[Long], tags: Seq[String], body: Option[String], fullUrl: Option[String], assetUrl: Option[String], excerpt: Option[String])

  /** The collection: its `upcoming` events, none when it is no array of objects. */
  final case class Collection(upcoming: Option[Seq[Event]])

  given Reads[Event] = Reads.JsObjectReads.andThen(
    (trimmedText("title") and lenient[Long]("startDate") and allOrEmpty[String]("tags") and trimmedText("body") and trimmedText("fullUrl") and trimmedText("assetUrl") and trimmedText("excerpt"))(Event.apply))

  given Reads[Collection] = lenient[Seq[Event]]("upcoming").map(Collection(_))
}
