package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.{SiteFilmId, SiteScreenId, SiteScreeningId}
import services.cinemas.common.WireReads.{firstOf, lenient, lenientSeq, lenientSeqField, objectNames, trimmedText}

/** The wire shapes of Helios's REST API (restapi.helios.pl), as it sends them: every field is optional, an absent,
 *  null or mistyped one reads as `None`. [[HeliosRest]] maps them to its screenings and film bodies. */
object HeliosRestWire {

  /** One `/screening` entry. */
  final case class Screening(id: Option[String], movieId: Option[SiteFilmId], screenId: Option[SiteScreenId], release: Option[String],
                             timeFrom: Option[String])

  /** One film an `/event` entry names. */
  final case class EventItem(movieId: Option[SiteFilmId])

  /** One `/event` entry. */
  final case class Event(screeningId: Option[SiteScreeningId], screenId: Option[SiteScreenId], release: Option[String], timeFrom: Option[String],
                         items: Option[Seq[EventItem]])

  /** One entry of a film's `ratings`: the Polish age certificate. */
  final case class Rating(symbol: Option[String], value: Option[String], description: Option[String])

  /** A `/movie/{id}` body. `posters` and `trailers` hold the FIRST entry only, `genres` the names of its objects. */
  final case class Movie(title: Option[String], originalTitle: Option[String], duration: Option[Int], description: Option[String],
                         filmCast: Option[String], director: Option[String], yearOfProduction: Option[String],
                         poster: Option[String], slug: Option[String], country: Option[String], genres: Seq[String],
                         trailer: Option[String], rating: Option[Rating])

  /** A `/screen/{id}` body. */
  final case class Screen(name: Option[String])

  private val filmId: Reads[Option[SiteFilmId]]     = lenient[String]("movieId").map(_.map(SiteFilmId(_)))
  private val screenId: Reads[Option[SiteScreenId]] = lenient[String]("screenId").map(_.map(SiteScreenId(_)))

  private given Reads[EventItem] = filmId.map(EventItem(_))
  private given Reads[Rating]    = (lenient[String]("symbol") and lenient[String]("value") and lenient[String]("description"))(Rating.apply)

  private given Reads[Screening] =
    (lenient[String]("id") and filmId and screenId and lenient[String]("release") and
      lenient[String]("screeningTimeFrom"))(Screening.apply)

  private given Reads[Event] =
    (lenient[String]("screeningId").map(_.map(SiteScreeningId(_))) and screenId and lenient[String]("release") and lenient[String]("timeFrom") and
      lenientSeqField[EventItem]("items"))(Event.apply)

  given Reads[Movie] = (
    lenient[String]("title") and lenient[String]("originalTitle") and lenient[Int]("duration") and lenient[String]("description") and
      lenient[String]("filmCast") and lenient[String]("director") and lenient[String]("yearOfProduction") and
      firstOf[String]("posters") and lenient[String]("slug") and trimmedText("country") and objectNames("genres") and
      firstOf[String]("trailers") and firstOf[Rating]("ratings")
  )(Movie.apply)

  given Reads[Screen] = lenient[String]("name").map(Screen(_))

  /** A `/screening` body: an array, a malformed entry dropped on its own. */
  val screeningsReads: Reads[Seq[Screening]] = lenientSeq[Screening]

  /** An `/event` body: an array, a malformed entry dropped on its own. */
  val eventsReads: Reads[Seq[Event]] = lenientSeq[Event]
}
