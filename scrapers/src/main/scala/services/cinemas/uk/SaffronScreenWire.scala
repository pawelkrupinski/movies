package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.{SiteFilmId, YoutubeVideoId}
import _root_.tools.WireReads.{trimmedText, trimmedTextAt}

/** The wire shapes of Saffron Screen's two WordPress collections, a page of each a JSON array. Every field is an optional trimmed text and every element decodes
 *  whatever its JSON type (a value that is no object has no fields), so only a page that is no array fails. The mapping is [[SaffronScreenParser]]'s. */
object SaffronScreenWire {

  /** A screening: the film it shows (by the film's `film_id`), its time ("02-01-2027 10:00:00") and its booking link. */
  final case class Screening(filmId: Option[SiteFilmId], time: Option[String], bookingUrl: Option[String])

  /** A film of the catalogue, by its `film_id`; the certificate is text or a number ("pg", 15). */
  final case class Film(filmId: Option[SiteFilmId], title: Option[String], link: Option[String], certificate: Option[String], director: Option[String], cast: Option[String],
                        image: Option[String], description: Option[String], details: Option[String], trailerYoutubeId: Option[YoutubeVideoId])

  /** A string or number as text, trimmed and non-blank; anything else none. */
  private val scalarText: Reads[Option[String]] = Reads {
    case JsString(text)   => JsSuccess(Some(text.trim).filter(_.nonEmpty))
    case JsNumber(number) => JsSuccess(Some(number.toString))
    case _                => JsSuccess(None)
  }

  given Reads[Screening] = (trimmedText("film_id").map(_.map(SiteFilmId(_))) and trimmedText("time") and trimmedText("booking_url"))(Screening.apply)

  given Reads[Film] =
    (trimmedText("film_id").map(_.map(SiteFilmId(_))) and trimmedTextAt(__ \ "title" \ "rendered") and trimmedText("link") and
      (__ \ "certificate").readNullable(using scalarText).map(_.flatten).orElse(Reads.pure(None)) and trimmedText("director") and trimmedText("cast") and
      trimmedText("image") and trimmedText("description") and trimmedText("details") and trimmedText("trailer_id").map(_.map(YoutubeVideoId(_))))(Film.apply)
}
