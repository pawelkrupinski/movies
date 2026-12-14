package services.cinemas.common

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{everywhere, lenient, lenientAt, present}

/** The wire shape of a Wix site's `wix-warmup-data`: the scheduled events its Events widgets list, found wherever in the data they sit
 *  (a widget's `events` array, an event page's `event`). An event of any shape decodes (all unknown); [[WixEventsClient]] and the UK Wix parsers map it. */
object WixEventsWire {

  /** One event: `scheduled` when it has a `scheduling` block, the rest as the venue typed it (the readers trim what they want trimmed). */
  final case class Event(scheduled: Boolean, id: Option[String], title: Option[String], description: Option[String], slug: Option[String],
                         imageUrl: Option[String], postalCode: Option[String], startDate: Option[String], scheduleTbd: Boolean) {

    /** [[title]], trimmed; none when blank. */
    def titleText: Option[String] = Event.text(title)
    def descriptionText: Option[String] = Event.text(description)
    def idText: Option[String] = Event.text(id)
    def slugText: Option[String] = Event.text(slug)
    def imageText: Option[String] = Event.text(imageUrl)
  }

  object Event {
    private def text(raw: Option[String]): Option[String] = raw.map(_.trim).filter(_.nonEmpty)
  }

  given Reads[Event] = (
    present("scheduling").map(_.isDefined) and lenient[String]("id") and lenient[String]("title") and lenient[String]("description") and
      lenient[String]("slug") and lenientAt[String](__ \ "mainImage" \ "url") and
      lenientAt[String](__ \ "location" \ "fullAddress" \ "postalCode") and
      lenientAt[String](__ \ "scheduling" \ "config" \ "startDate") and
      lenientAt[Boolean](__ \ "scheduling" \ "config" \ "scheduleTbd").map(_.contains(true))
  )(Event.apply)

  /** Every list the data's `events` keys hold, each an array of scheduled or unscheduled events: none at all means no Events widget. */
  val eventLists: Reads[Seq[Seq[Event]]] = everywhere[Seq[Event]]("events")

  /** Every event of the data's `event` keys (an event page's own event). */
  val singleEvents: Reads[Seq[Event]] = everywhere[Event]("event")
}
