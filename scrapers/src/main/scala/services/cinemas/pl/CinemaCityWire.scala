package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.SiteFilmId
import services.cinemas.common.WireReads.{lenient, lenientIntOrString, lenientSeq, lenientSeqField}

/** The wire shapes of Cinema City's quickbook data API and film pages, as the site sends them. Every field the
 *  client tolerates the absence of is an `Option`; the mapping to domain values is `CinemaCityClient`'s. */
object CinemaCityWire {

  /** `body.dates` of `dates/in-cinema/...`: ISO dates with screenings. */
  final case class DatesResponse(dates: Seq[String])

  /** One entry of `body.films` (a malformed one is dropped on its own by [[DayResponse]]'s reads). */
  final case class Film(id: Option[SiteFilmId], name: Option[String], posterLink: Option[String], videoLink: Option[String],
                        link: Option[String], length: Option[Int], releaseYear: Option[Int])

  /** One entry of `body.events`: a screening of film `filmId`. */
  final case class Event(filmId: Option[SiteFilmId], eventDateTime: Option[String], bookingLink: Option[String],
                         auditorium: Option[String], attributes: Option[Seq[String]])  // wire name `attributeIds`

  /** `body` of `film-events/in-cinema/.../at-date/...`; both lists are required (a body without them is a failed read). */
  final case class DayResponse(films: Seq[Film], events: Seq[Event])

  /** The `filmDetails` blob embedded in a film page. */
  final case class FilmDetailsBlob(cast: Option[String], directors: Option[String], synopsis: Option[String],
                                   releaseCountry: Option[String], categoriesAttributes: Option[Seq[String]],
                                   videoLink: Option[String], mediaList: Option[Seq[Media]], ageRestrictionName: Option[String])

  final case class Media(`type`: Option[String], url: Option[String])

  given Reads[DatesResponse] = (__ \ "body" \ "dates").read[Seq[String]].map(DatesResponse(_))

  private given Reads[Film] = (
    lenient[String]("id").map(_.map(SiteFilmId(_))) and lenient[String]("name") and lenient[String]("posterLink") and lenient[String]("videoLink") and
      lenient[String]("link") and lenient[Int]("length") and lenientIntOrString("releaseYear")
  )(Film.apply)

  private given Reads[Event] = (
    lenient[String]("filmId").map(_.map(SiteFilmId(_))) and lenient[String]("eventDateTime") and lenient[String]("bookingLink") and
      lenient[String]("auditorium") and lenient[Seq[String]]("attributeIds")
  )(Event.apply)

  given Reads[DayResponse] = (__ \ "body").read(using (
    (__ \ "films").read(using lenientSeq[Film]) and (__ \ "events").read(using lenientSeq[Event])
  )(DayResponse.apply))

  private given Reads[Media] = (lenient[String]("type") and lenient[String]("url"))(Media.apply)

  given Reads[FilmDetailsBlob] = (
    lenient[String]("cast") and lenient[String]("directors") and lenient[String]("synopsis") and lenient[String]("releaseCountry") and
      lenientSeqField[String]("categoriesAttributes") and lenient[String]("videoLink") and lenientSeqField[Media]("mediaList") and
      lenient[String]("ageRestrictionName")
  )(FilmDetailsBlob.apply)
}
