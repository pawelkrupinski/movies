package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, lenientAt, lenientObject}

/** The wire shapes of the Gwyn Hall events plugin's REST list: the events, each with its own date object and its recurring instances. Every field is optional raw text
 *  (the mapping, [[GwynHallParser]], trims it where it reads it as text); an event, a date and an instance are JSON objects. */
object GwynHallWire {

  /** A moment of an event: the day (`event_date`, else `date`), the clock `start_time`..`end_time`, whether it is cancelled, its booking link and its room's title.
   *  The event itself, its `date` object and every recurring instance carry these. */
  final case class Occurrence(eventDate: Option[String], date: Option[String], startTime: Option[String], endTime: Option[String], cancelled: Boolean, bookingUrl: Option[String], roomTitle: Option[String])

  /** An event: the film's title, page, poster and synopsis; its own occurrence (the event's object read as one), its `date` object and its `recurring_instances` (none when the list holds an element that is no object). */
  final case class Event(title: Option[String], permalink: Option[String], featuredImage: Option[String], content: Option[String], own: Occurrence, date: Option[Occurrence], instances: Option[Seq[Occurrence]])

  /** The list: its events, none when `events` is no array of objects. */
  final case class Feed(events: Option[Seq[Event]])

  given Reads[Occurrence] = Reads.JsObjectReads.andThen(
    (lenient[String]("event_date") and lenient[String]("date") and lenient[String]("start_time") and lenient[String]("end_time") and lenient[Boolean]("cancelled").map(_.contains(true)) and
      lenient[String]("booking_url") and lenientAt[String](__ \ "location" \ "title"))(Occurrence.apply))

  given Reads[Event] = Reads.JsObjectReads.andThen(
    (lenient[String]("title") and lenient[String]("permalink") and lenient[String]("featured_image") and lenient[String]("content") and Reads.of[Occurrence] and
      lenientObject[Occurrence]("date") and lenient[Seq[Occurrence]]("recurring_instances"))(Event.apply))

  given Reads[Feed] = lenient[Seq[Event]]("events").map(Feed(_))
}
