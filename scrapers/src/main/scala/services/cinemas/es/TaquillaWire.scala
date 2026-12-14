package services.cinemas.es

import models.ImdbId
import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, lenientAt, lenientSeqAt, lenientSeqField, lenientSeqOrEmpty}
import services.cinemas.es.SpanishFeedText.text

/** The wire shapes of taquilla.com's venue endpoints: the calendar and a day's events with their films' catalogue rows.
 *  Every field is absent when missing or mistyped; the mapping to domain values is [[TaquillaParser]]'s. */
object TaquillaWire {

  /** `objects` of the calendar endpoint: the count of screenings of each day (`None`: no calendar at all, an empty `[]`: a venue selling nothing). */
  final case class Calendar(counts: Option[Map[String, BigDecimal]])

  /** One day's body: the events (`None` when the body holds no `objects` array: not a day's listing) and the films' rows by entity id. */
  final case class Day(events: Option[Seq[Event]], entities: Map[String, Entity]) {
    /** The catalogue row of the film keyed `key`. */
    def infoOf(key: String): Option[MovieInfo] = entities.get(key).flatMap(_.info)
  }

  /** One film in one language version shown that day. */
  final case class Event(mainEntityId: Option[TaquillaEntityId], entityName: Option[String], eventName: Option[String], datetime: Option[String],
                         entityImgUrl: Option[String], entityNameUrl: Option[String], sessions: Seq[Session]) {
    /** The film's id as text, the key of `entity_map`. */
    def entityKey: Option[String] = mainEntityId.map(id => id.value.toString)
  }

  /** One session; `sellLink` is the first ticketing link of its `p` list. */
  final case class Session(time: Option[String], sname: Option[String], sminpriceUrl: Option[String], sellLink: Option[String])

  /** A film's catalogue row: `details.movie_info`. */
  final case class Entity(info: Option[MovieInfo])

  final case class MovieInfo(datePublished: Option[String], duration: Option[String], countryOfOrigin: Option[String], genres: Option[String],
                             originalTitle: Option[String], firstRelease: Option[String], synopsis: Option[String], actors: Option[String],
                             director: Option[String], imdbId: Option[ImdbId], trailer: Option[String], contentRating: Option[String]) {
    /** The IMDb id as text. */
    def imdbTitle: Option[String] = imdbId.map(_.value)
  }

  private val count: Reads[Option[BigDecimal]] = Reads.JsNumberReads.map(n => Option(n.value)).orElse(Reads.pure(None))

  private val emptyList: Reads[Map[String, BigDecimal]] = Reads.JsArrayReads.filter(_.value.isEmpty).map(_ => Map.empty)

  private val days: Reads[Map[String, BigDecimal]] =
    Reads.mapReads[Option[BigDecimal]](using count).map(_.collect { case (day, Some(n)) => day -> n })

  given Reads[Calendar] = (__ \ "objects").readNullable(using days.orElse(emptyList)).map(Calendar(_)).orElse(Reads.pure(Calendar(None)))

  private given Reads[Session] = (
    text("time") and text("sname") and text("sminprice_url") and
      lenientSeqAt[Option[String]](__ \ "p")(using text("sell_link")).map(_.flatten.headOption)
  )(Session.apply)

  private given Reads[Event] = (
    lenient[Long]("main_entity_id").map(_.map(TaquillaEntityId(_))) and text("entity_name") and text("event_name") and text("datetime") and
      text("entity_img_url") and text("entity_name_url") and lenientSeqOrEmpty[Session]("sessions")
  )(Event.apply)

  private given Reads[MovieInfo] = (
    text("date_published") and text("duration") and text("country_of_origin") and text("genres") and text("original_title") and
      text("first_release") and text("synopsis") and text("actors") and text("director") and text("imdb_id").map(_.map(ImdbId(_))) and text("trailer") and text("content_rating")
  )(MovieInfo.apply)

  private given Reads[Entity] = lenientAt[MovieInfo](__ \ "details" \ "movie_info").map(Entity(_))

  given Reads[Day] = (lenientSeqField[Event]("objects") and lenient[Map[String, Entity]]("entity_map").map(_.getOrElse(Map.empty)))(Day.apply)
}

/** A film's id in taquilla.com's catalogue (CLAUDE.md, "Typed ids, not strings"). */
opaque type TaquillaEntityId = Long

object TaquillaEntityId {
  def apply(value: Long): TaquillaEntityId = value
  extension (id: TaquillaEntityId) def value: Long = id
  given CanEqual[TaquillaEntityId, TaquillaEntityId] = CanEqual.derived
}
