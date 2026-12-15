package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, lenientAt, present, trimmedText}

/** The wire shapes of The Events Calendar plugin's REST list: a page with its events and page count, an event with its title, start, description, page, still and id.
 *  Every field is optional and an event is a JSON object. The mapping is [[EventsCalendarCinemaParser]]'s. */
object EventsCalendarWire {

  /** An event: trimmed title, `start_date`, page `url`; the raw description HTML; the still's `image.url` (non-empty); and the `id` as the JSON the plugin sends it (a number, or a quoted string). */
  final case class Event(title: Option[String], startDate: Option[String], description: Option[String], url: Option[String], imageUrl: Option[String], id: Option[String])

  /** A page: its events (none when `events` is no array of objects) and the `total_pages` it states. */
  final case class Page(events: Option[Seq[Event]], totalPages: Option[Int])

  given Reads[Event] = Reads.JsObjectReads.andThen(
    (trimmedText("title") and trimmedText("start_date") and lenient[String]("description") and trimmedText("url") and
      lenientAt[String](__ \ "image" \ "url").map(_.filter(_.nonEmpty)) and present("id").map(_.map(_.toString)))(Event.apply))

  given Reads[Page] = (lenient[Seq[Event]]("events") and lenient[Int]("total_pages"))(Page.apply)
}
