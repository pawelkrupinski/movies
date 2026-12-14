package services.cinemas.pl

import services.cinemas.common.SiteEventId
import _root_.tools.WireReads.{lenient, lenientSeqField}
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The wire shape of an MSI portal's event-labels feed (`Repertoire/GetShortEventsWithFilters`), as the box office
 *  sends it: each event's filters, each with its items' names. Every field is optional. The labels it reads into
 *  are [[MsiClient]]'s. */
object MsiWire {

  /** One filter item: its label. */
  final case class Item(name: Option[String])

  /** One filter of an event ("category-filter", "age-group-filter", ...) and its items. */
  final case class Filter(filterName: Option[String], filterItems: Option[Seq[Item]])

  /** One event and the filters it was filed under; `eventId` is a number. */
  final case class Event(eventId: Option[SiteEventId], filters: Option[Seq[Filter]])

  /** The feed: its events. */
  final case class Feed(filtersForEvent: Option[Seq[Event]])

  private given Reads[Item]   = lenient[String]("name").map(Item(_))
  private given Reads[Filter] = (lenient[String]("filterName") and lenientSeqField[Item]("filterItems"))(Filter.apply)
  private given Reads[Event]  = (lenient[Long]("eventId").map(_.map(id => SiteEventId(id.toString))) and lenientSeqField[Filter]("filters"))(Event.apply)

  given Reads[Feed] = lenientSeqField[Event]("filtersForEvent").map(Feed(_))
}
