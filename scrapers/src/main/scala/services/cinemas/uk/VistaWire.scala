package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.{SiteFilmId, SiteScreenId}
import _root_.tools.WireReads.{lenient, lenientAt, lenientSeqAt}

/** The wire shapes of a Vista chain's `ocapi/v1` answers (Odeon's `WSVistaWebClient`, Curzon's `digital-api`): the `sites` roster,
 *  the `film-screening-dates` horizon and a day's `showtimes` with the `relatedData` blocks its rows refer to. Every field the
 *  parser tolerates the absence of is an `Option`, and an entry of any shape decodes (all unknown); the mapping is [[VistaParser]]'s. */
object VistaWire {

  final case class Site(id: Option[String], name: Option[String])
  final case class Sites(sites: Seq[Site])

  final case class ScreeningSite(siteId: Option[VistaSiteId])
  final case class FilmScreening(sites: Seq[ScreeningSite])
  final case class ScreeningDate(businessDate: Option[String], filmScreenings: Seq[FilmScreening])
  final case class ScreeningDates(filmScreeningDates: Seq[ScreeningDate])

  /** One `showtimes[]` row; `attributeIds` its `attributeIds` array, `startsAt` its `schedule.startsAt`, `requires3dGlasses` false when absent or no boolean. */
  final case class Showtime(id: Option[String], siteId: Option[VistaSiteId], filmId: Option[SiteFilmId], screenId: Option[SiteScreenId],
                            startsAt: Option[String], requires3dGlasses: Boolean, attributeIds: Option[Seq[String]])

  /** A film's `castAndCrew[]` entry: a person of `relatedData.castAndCrew` and the roles they play in it. */
  final case class Credit(memberId: Option[VistaPersonId], roles: Option[Seq[String]])

  /** A `relatedData.films[]` entry; `title`, `synopsis` and `shortSynopsis` are their `.text`, `genreIds` its `genreIds` array. */
  final case class Film(id: Option[SiteFilmId], title: Option[String], synopsis: Option[String], shortSynopsis: Option[String],
                        runtimeInMinutes: Option[Int], genreIds: Option[Seq[String]], releaseDate: Option[String],
                        trailerUrl: Option[String], censorRatingId: Option[String], credits: Seq[Credit])

  /** A `relatedData` screen, attribute or genre: its id and `name.text`. */
  final case class Named(id: Option[String], name: Option[String])

  /** A `relatedData.castAndCrew[]` person, the parts of its `name`. */
  final case class Person(id: Option[VistaPersonId], givenName: Option[String], middleName: Option[String], familyName: Option[String])

  /** A `relatedData.censorRatings[]` entry: its id and `classification.text`. */
  final case class CensorRating(id: Option[String], classification: Option[String])

  final case class Showtimes(showtimes: Seq[Showtime], films: Seq[Film], screens: Seq[Named], attributes: Seq[Named],
                             castAndCrew: Seq[Person], genres: Seq[Named], censorRatings: Seq[CensorRating])

  /** The `.text` of the localised object at `field` (`{"text": "..."}`). */
  private def text(field: String): Reads[Option[String]] = lenientAt[String](__ \ field \ "text")

  given Reads[Site]  = (lenient[String]("id") and text("name"))(Site.apply)
  given Reads[Sites] = lenientSeqAt[Site](__ \ "sites").map(Sites(_))

  private given Reads[ScreeningSite]  = lenient[String]("siteId").map(id => ScreeningSite(id.map(VistaSiteId(_))))
  private given Reads[FilmScreening]  = lenientSeqAt[ScreeningSite](__ \ "sites").map(FilmScreening(_))
  private given Reads[ScreeningDate]  = (lenient[String]("businessDate") and lenientSeqAt[FilmScreening](__ \ "filmScreenings"))(ScreeningDate.apply)
  given Reads[ScreeningDates]         = lenientSeqAt[ScreeningDate](__ \ "filmScreeningDates").map(ScreeningDates(_))

  private given Reads[Showtime] = (
    lenient[String]("id") and lenient[String]("siteId").map(_.map(VistaSiteId(_))) and lenient[String]("filmId").map(_.map(SiteFilmId(_))) and
      lenient[String]("screenId").map(_.map(SiteScreenId(_))) and lenientAt[String](__ \ "schedule" \ "startsAt") and
      lenient[Boolean]("requires3dGlasses").map(_.getOrElse(false)) and lenient[Seq[String]]("attributeIds")
  )(Showtime.apply)

  private given Reads[Credit] = (lenient[String]("castAndCrewMemberId").map(_.map(VistaPersonId(_))) and lenient[Seq[String]]("roles"))(Credit.apply)

  private given Reads[Film] = (
    lenient[String]("id").map(_.map(SiteFilmId(_))) and text("title") and text("synopsis") and text("shortSynopsis") and
      lenient[Int]("runtimeInMinutes") and lenient[Seq[String]]("genreIds") and lenient[String]("releaseDate") and
      lenient[String]("trailerUrl") and lenient[String]("censorRatingId") and lenientSeqAt[Credit](__ \ "castAndCrew")
  )(Film.apply)

  private given Reads[Named]        = (lenient[String]("id") and text("name"))(Named.apply)
  private given Reads[CensorRating] = (lenient[String]("id") and text("classification"))(CensorRating.apply)
  private given Reads[Person] = (
    lenient[String]("id").map(_.map(VistaPersonId(_))) and lenientAt[String](__ \ "name" \ "givenName") and
      lenientAt[String](__ \ "name" \ "middleName") and lenientAt[String](__ \ "name" \ "familyName")
  )(Person.apply)

  given Reads[Showtimes] = (
    lenientSeqAt[Showtime](__ \ "showtimes") and lenientSeqAt[Film](__ \ "relatedData" \ "films") and
      lenientSeqAt[Named](__ \ "relatedData" \ "screens") and lenientSeqAt[Named](__ \ "relatedData" \ "attributes") and
      lenientSeqAt[Person](__ \ "relatedData" \ "castAndCrew") and lenientSeqAt[Named](__ \ "relatedData" \ "genres") and
      lenientSeqAt[CensorRating](__ \ "relatedData" \ "censorRatings")
  )(Showtimes.apply)
}
