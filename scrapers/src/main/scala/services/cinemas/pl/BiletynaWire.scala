package services.cinemas.pl

import services.cinemas.common.SiteEventId
import _root_.tools.WireReads.{lenient, lenientAt, trimmedText}
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The wire shapes of biletyna.pl: the place page's JSON-LD events, the `/ajax/events` feed's records and the place
 *  page's `get_filter` variable. Every field is optional (an absent, null or mistyped one reads as `None`) and every
 *  value decodes, so a record the old hand lookups skipped still counts toward a page's size. The mapping to
 *  screenings is [[BiletynaClient]]'s. */
object BiletynaWire {

  /** One schema.org event of the place's `events`: `types` is its `@type` (a string or an array of them). */
  final case class LdEvent(types: Seq[String], name: Option[String], startDate: Option[String], url: Option[String],
                           image: Option[String], duration: Option[String])

  /** A JSON-LD node: `events` is the array it lists, `None` when it has none. */
  final case class LdNode(events: Option[Seq[LdEvent]])

  /** One record of the event feed. */
  final case class FeedRecord(eventId: Option[SiteEventId], artistName: Option[String], eventDate: Option[String], filmPath: Option[String],
                              category: Option[Int], artwork: Option[Long], format: Option[String], dubbing: Option[String],
                              hallPath: Option[String])

  object FeedRecord {
    /** A record that carries no field. */
    val Empty: FeedRecord = FeedRecord(None, None, None, None, None, None, None, None, None)
  }

  /** What a feed page's `events` holds: its records (the values of an object keyed by event id, or an array), or anything else. */
  enum FeedEvents {
    case Records(records: Seq[FeedRecord])
    case Unexpected(shown: String)
  }

  /** One feed page: whether its `status` says `false` (a failed read; an absent or mistyped one does not) and its `events` (`None` when absent). */
  final case class FeedPage(failed: Boolean, events: Option[FeedEvents])

  /** The place page's `get_filter` variable: the hall of its first entry. */
  final case class HallFilter(hall: Option[HallId])

  private val types: Reads[Seq[String]] =
    (lenient[String]("@type") and lenient[Seq[String]]("@type"))((one, many) => one.map(Seq(_)).orElse(many).getOrElse(Nil))

  private given Reads[LdEvent] =
    (types and trimmedText("name") and lenient[String]("startDate") and lenient[String]("url") and lenient[String]("image") and
      lenient[String]("duration"))(LdEvent.apply)

  given Reads[LdNode] = lenient[Seq[LdEvent]]("events").map(LdNode(_))

  given Reads[FeedRecord] =
    (lenient[Long]("event_id").map(_.map(id => SiteEventId(id.toString))) and trimmedText("artist_name") and lenient[String]("event_date") and lenient[String]("v2_artist_seo_url") and
      lenient[Int]("category_id") and lenient[Long]("thumb_file_id") and lenient[String]("event_movie_format") and
      lenient[String]("event_movie_dubbing") and lenient[String]("v2_hall_seo_url"))(FeedRecord.apply)

  private val feedEvents: Reads[FeedEvents] = Reads {
    case records: JsObject => JsSuccess(FeedEvents.Records(records.values.toSeq.map(_.as[FeedRecord])))
    case records: JsArray  => JsSuccess(FeedEvents.Records(records.value.toSeq.map(_.as[FeedRecord])))
    case other             => JsSuccess(FeedEvents.Unexpected(other.toString))
  }

  given Reads[FeedPage] = (lenient[Boolean]("status").map(_.contains(false)) and (__ \ "events").readNullable(using feedEvents))(FeedPage.apply)

  given Reads[HallFilter] = lenientAt[Long](__ \ "0" \ "hall_id").map(id => HallFilter(id.map(HallId(_))))
}
