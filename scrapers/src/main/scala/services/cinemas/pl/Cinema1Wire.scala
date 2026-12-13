package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.{SiteFilmId, SiteScreenId}
import services.cinemas.common.WireReads.{lenient, lenientSeq, trimmedText}

/** The wire shapes of Cinema1's "POSitive Cinema" REST API (`restapi.cinemaone.pl`). Every field the client
 *  tolerates the absence of is an `Option`; the mapping to domain values is `Cinema1Client`'s. */
object Cinema1Wire {

  /** One entry of `/cinema/{id}/screening`. */
  final case class Screening(id: Option[String], movieId: Option[SiteFilmId], screenId: Option[SiteScreenId],
                             screeningTimeFrom: Option[String], printType: Option[String], speakingType: Option[String])

  /** One entry of `/cinema/{id}/screenhead`: a room. */
  final case class ScreenHead(id: Option[String], name: Option[String])

  final case class Genre(name: Option[String])
  final case class Rating(value: Option[String])

  /** The `/movie/{id}` response. */
  final case class Movie(title: Option[String], description: Option[String], filmCast: Option[String], director: Option[String],
                         duration: Option[Int], yearOfProduction: Option[String], country: Option[String],
                         genres: Option[Seq[Genre]], posters: Option[Seq[String]], ratings: Option[Seq[Rating]],
                         originalTitle: Option[String], premiereDate: Option[String])

  given Reads[Screening] = (
    lenient[String]("id") and lenient[String]("movieId").map(_.map(SiteFilmId(_))) and lenient[String]("screenId").map(_.map(SiteScreenId(_))) and
      lenient[String]("screeningTimeFrom") and lenient[String]("printType") and lenient[String]("speakingType")
  )(Screening.apply)

  given Reads[ScreenHead] = (lenient[String]("id") and lenient[String]("name"))(ScreenHead.apply)

  /** A listing array whose malformed entries are dropped on their own; a body that is no array fails. */
  def screeningsReads: Reads[Seq[Screening]] = lenientSeq[Screening]
  def screenHeadsReads: Reads[Seq[ScreenHead]] = lenientSeq[ScreenHead]

  private given Reads[Genre]  = lenient[String]("name").map(Genre(_))
  private given Reads[Rating] = lenient[String]("value").map(Rating(_))

  given Reads[Movie] = (
    trimmedText("title") and trimmedText("description") and lenient[String]("filmCast") and lenient[String]("director") and
      lenient[Int]("duration") and lenient[String]("yearOfProduction") and lenient[String]("country") and
      lenient[Seq[Genre]]("genres") and lenient[Seq[String]]("posters") and lenient[Seq[Rating]]("ratings") and
      trimmedText("originalTitle") and trimmedText("premiereDate")
  )(Movie.apply)
}
