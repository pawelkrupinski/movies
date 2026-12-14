package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.lenient

/** The wire shape of The Capitol Horsham's `/wp-json/wp/v2/events` answer: an array of events, of which the parser reads the page link and the CSS classes. */
object CapitolHorshamWire {

  final case class Event(classList: Option[Seq[String]], link: Option[String])

  given Reads[Event] = (lenient[Seq[String]]("class_list") and lenient[String]("link"))(Event.apply)
}
