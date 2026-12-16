package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{entries, lenient, lenientAt, trimmedText, trimmedTextAt}

/** The wire shapes of a Spektrix client's public v3 lists (`events`, `instances`, `venues`) and of one `plans/<id>` answer ([[SpektrixClient]] maps them).
 *  Every field is optional and read as the old hand lookups did (an absent, null or mistyped one is unknown), so any element decodes; a client's own
 *  `attribute_*` fields, which no class can name, are kept as [[Attributes]]. */
object SpektrixWire {

  /** The string-valued and the true-valued entries of an event or instance, in the answer's order: where a client files its facts under names of its own. */
  final case class Attributes(texts: Seq[(String, String)], flags: Seq[String])

  object Attributes {
    val Empty: Attributes = Attributes(Nil, Nil)

    given Reads[Attributes] =
      (entries[String] and entries[Boolean].map(_.collect { case (key, true) => key }))(Attributes.apply).orElse(Reads.pure(Empty))
  }

  /** An event, by its `id`: what the box office sells, its slot `duration` in minutes and the client's attributes. */
  final case class Event(id: Option[String], name: Option[String], duration: Option[Int], imageUrl: Option[String], webUrl: Option[String], description: Option[String],
                         attributes: Attributes)

  /** The event or building a performance or plan points at, by its `id`. */
  final case class Ref(id: Option[String])

  object Ref {
    /** The `id` of the object at `field`; unknown when the field or its id is absent, null or no string. */
    def at(field: String): Reads[Ref] = lenientAt[String](__ \ field \ "id").map(Ref(_))
  }

  /** A performance: its event, its plan, wall-clock `start`, whether it is `cancelled` (only a JSON `true`) and the client's attributes. */
  final case class Instance(cancelled: Boolean, event: Ref, start: Option[String], plan: Option[SpektrixPlanId], attributes: Attributes)

  /** A building of the client, from its `venues` list. */
  final case class Venue(id: Option[String], name: Option[String])

  /** One plan (a room's seating): the building it is in. */
  final case class Plan(venue: Ref)

  given Reads[Event] =
    (lenient[String]("id") and trimmedText("name") and lenient[Int]("duration") and trimmedText("imageUrl") and trimmedText("webUrl") and trimmedText("description") and
      summon[Reads[Attributes]])(Event.apply)

  given Reads[Instance] =
    (lenient[Boolean]("cancelled").map(_.contains(true)) and Ref.at("event") and lenient[String]("start") and
      lenient[String]("planId").map(_.map(SpektrixPlanId(_))) and summon[Reads[Attributes]])(Instance.apply)

  given Reads[Venue] = (trimmedText("id") and trimmedText("name"))(Venue.apply)

  given Reads[Plan] = trimmedTextAt(__ \ "venue" \ "id").map(id => Plan(Ref(id)))
}
