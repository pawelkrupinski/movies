package services.cinemas.pl

import _root_.tools.WireReads.{lenient, lenientAt, trimmedText, trimmedTextAt}
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The wire shapes of a VisualSoft instance's `repertoire/list.json` feed, as it sends them: every field is optional
 *  (an absent, null or mistyped one reads as `None`). The mapping to screenings is [[SystemBiletowyClient]]'s. */
object SystemBiletowyWire {

  /** A record's `event`: the film's own fields (blank ones are `None`), `description` as sent and `duration` as a number. */
  final case class Event(category: Option[String], director: Option[String], originalTitle: Option[String], year: Option[String],
                         country: Option[String], movieType: Option[String], description: Option[String], duration: Option[Int])

  /** One screening. `id` is read as text whatever its JSON type, absent only when the record has no `id` at all. */
  final case class Record(id: Option[String], title: Option[String], date: Option[String], url: Option[String], image: Option[String],
                          event: Event, institutionName: Option[String], locationName: Option[String])

  /** What the feed's `repertoires` holds: its records (the values of an object keyed by screening id, or an array), or anything else. */
  enum Repertoires {
    case Records(records: Seq[Record])
    case Unexpected(shown: String)
  }

  /** The feed: its records, or the error answer (`{"error":"<message>","code":<n>}`) an instance gives instead. */
  final case class Feed(repertoires: Option[Repertoires], error: Option[String], code: Option[Int])

  private val textOfId: Reads[Option[String]] =
    (__ \ "id").read(using Reads.StringReads.orElse(Reads.JsValueReads.map(_.toString))).map(Option(_)).orElse(Reads.pure(None))

  private given Reads[Event] =
    (lenient[String]("category") and trimmedText("director") and trimmedText("oryginal_title") and trimmedText("year") and
      trimmedText("country") and trimmedText("movieType") and lenient[String]("description") and lenient[Int]("duration"))(Event.apply)

  private given Reads[Record] =
    (textOfId and lenient[String]("title") and lenient[String]("date") and lenient[String]("url") and lenient[String]("image") and
      lenient[Event]("event").map(_.getOrElse(Event(None, None, None, None, None, None, None, None))) and
      lenientAt[String](__ \ "location" \ "institution_name") and trimmedTextAt(__ \ "location" \ "name"))(Record.apply)

  private val repertoires: Reads[Repertoires] = Reads {
    case records: JsObject => JsSuccess(Repertoires.Records(records.values.toSeq.map(_.as[Record])))
    case records: JsArray  => JsSuccess(Repertoires.Records(records.value.toSeq.map(_.as[Record])))
    case other             => JsSuccess(Repertoires.Unexpected(other.toString))
  }

  given Reads[Feed] =
    ((__ \ "repertoires").read(using repertoires).map(Option(_)).orElse(Reads.pure(None)) and lenient[String]("error") and lenient[Int]("code"))(Feed.apply)
}
