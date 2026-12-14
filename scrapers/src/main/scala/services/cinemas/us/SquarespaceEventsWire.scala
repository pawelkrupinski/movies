package services.cinemas.us

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, trimmedText}

/** The wire shape of a Squarespace events collection (`?format=json`), as the site sends it. Every field the client
 *  tolerates the absence of is an `Option`; the mapping to domain values is [[SquarespaceEventsClient]]'s. */
object SquarespaceEventsWire {

  /** One upcoming event (HTML in `body` and `excerpt`, `startDate` in epoch milliseconds). */
  final case class Event(title: Option[String], body: Option[String], assetUrl: Option[String], excerpt: Option[String], fullUrl: Option[String], startDate: Option[Long])

  private val eventFields: Reads[Event] = (
    trimmedText("title") and trimmedText("body") and trimmedText("assetUrl") and trimmedText("excerpt") and trimmedText("fullUrl") and lenient[Long]("startDate")
  )(Event.apply)

  private given Reads[Event] = Reads.JsObjectReads.andThen(eventFields)

  /** `upcoming`: every entry must be an event object, or the body is no events collection. */
  val upcomingReads: Reads[Seq[Event]] = (__ \ "upcoming").read[Seq[Event]]
}
