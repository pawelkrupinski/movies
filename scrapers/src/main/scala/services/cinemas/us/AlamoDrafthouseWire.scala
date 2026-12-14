package services.cinemas.us

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{firstOf, lenient, lenientAt, lenientObject, lenientSeqOrEmpty, trimmedText}

/** The wire shapes of Alamo Drafthouse's `v2/schedule` answers (a venue's sessions and the per-show detail), as the
 *  site sends them. Every field the parser tolerates the absence of is an `Option` or an empty list; the mapping to
 *  domain values is [[AlamoDrafthouseParser]]'s. Strings are as sent: the mapping trims the ones it reads as text. */
object AlamoDrafthouseWire {

  /** A venue's answer: `data` with its presentations, formats, market roster and sessions (all empty when absent). */
  final case class Venue(presentations: Seq[Presentation], formats: Seq[Format], market: Seq[Market], sessions: Seq[Session])

  /** One way a film is presented; `show` is the film itself. */
  final case class Presentation(isHidden: Boolean, slug: Option[String], show: Option[PresentationShow])

  final case class PresentationShow(slug: Option[String], title: Option[String], firstPosterUri: Option[String], certification: Option[String])

  final case class Format(slug: Option[String], title: Option[String])

  final case class Market(cinemas: Seq[MarketCinema])

  final case class MarketCinema(slug: Option[String], id: Option[AlamoCinemaId])

  final case class Session(cinemaId: Option[AlamoCinemaId], sessionId: Option[AlamoSessionId], isHidden: Boolean, presentationSlug: Option[String],
                           showTimeClt: Option[String], screenNumber: Option[String], formatSlug: Option[String], sessionAttributeSlugs: Seq[String])

  /** `data.presentation.show` of the per-show answer. */
  final case class Detail(description: Option[String], actors: Seq[String], directors: Seq[String], runtimeMinutes: Option[Int],
                          nationalReleaseDateUtc: Option[String], title: Option[String], headline: Option[String], genres: Seq[String],
                          firstPosterUri: Option[String], trailerVideoUri: Option[String], certification: Option[String])

  private final case class Poster(uri: Option[String])
  private given Reads[Poster] = trimmedText("uri").map(Poster(_))

  private final case class Trailer(videoUri: Option[String])
  private given Reads[Trailer] = trimmedText("videoUri").map(Trailer(_))

  private val strings: String => Reads[Seq[String]] = name => lenient[Seq[String]](name).map(_.getOrElse(Nil))

  private given Reads[PresentationShow] = (
    trimmedText("slug") and trimmedText("title") and firstOf[Poster]("posterImages").map(_.flatMap(_.uri)) and lenient[String]("certification")
  )(PresentationShow.apply)

  /** `isHidden`, false when absent or no boolean. */
  private val hidden: Reads[Boolean] = lenient[Boolean]("isHidden").map(_.getOrElse(false))

  private given Reads[Presentation] = (hidden and trimmedText("slug") and lenientObject[PresentationShow]("show"))(Presentation.apply)

  private given Reads[Format] = (trimmedText("slug") and trimmedText("title"))(Format.apply)

  private given Reads[MarketCinema] = (lenient[String]("slug") and lenient[String]("id").map(_.map(AlamoCinemaId(_))))(MarketCinema.apply)

  private given Reads[Market] = lenientSeqOrEmpty[MarketCinema]("cinemas").map(Market(_))

  private given Reads[Session] = (
    lenient[String]("cinemaId").map(_.map(AlamoCinemaId(_))) and lenient[String]("sessionId").map(_.map(AlamoSessionId(_))) and hidden and lenient[String]("presentationSlug") and
      lenient[String]("showTimeClt") and trimmedText("screenNumber") and lenient[String]("formatSlug") and strings("sessionAttributeSlugs")
  )(Session.apply)

  private given Reads[Venue] = (
    lenientSeqOrEmpty[Presentation]("presentations") and lenientSeqOrEmpty[Format]("formats") and
      lenientSeqOrEmpty[Market]("market") and lenientSeqOrEmpty[Session]("sessions")
  )(Venue.apply)

  /** The body's `data`; an empty venue when it is absent or no object. */
  val venueReads: Reads[Venue] = lenientObject[Venue]("data").map(_.getOrElse(Venue(Nil, Nil, Nil, Nil)))

  private given Reads[Detail] = (
    trimmedText("description") and strings("actors") and strings("directors") and lenient[Int]("runtimeMinutes") and
      trimmedText("nationalReleaseDateUtc") and trimmedText("title") and
      trimmedText("headline") and strings("genres") and firstOf[Poster]("posterImages").map(_.flatMap(_.uri)) and
      lenientObject[Trailer]("trailer").map(_.flatMap(_.videoUri)) and trimmedText("certification")
  )(Detail.apply)

  /** The per-show answer's `data.presentation.show`; an empty detail when absent. */
  val detailReads: Reads[Detail] =
    lenientAt[Detail](__ \ "data" \ "presentation" \ "show").map(_.getOrElse(Detail(None, Nil, Nil, None, None, None, None, Nil, None, None, None)))
}
