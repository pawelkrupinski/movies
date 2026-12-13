package services.cinemas.pl

import play.api.libs.json.*
import services.cinemas.common.WireReads.lenientAt

/** The wire shape of Kino Bajka Błonie's `base_cinema_film_dates` answer, `{success, data: {html}}`. The mapping is
 *  `KinoBajkaBlonieClient`'s. */
object KinoBajkaBlonieWire {

  /** The answer: the rendered day cards, absent when the answer is anything else (WordPress's bare `0`, `{"success":false}`). */
  final case class FilmDates(html: Option[String])

  given Reads[FilmDates] = lenientAt[String](__ \ "data" \ "html").map(FilmDates(_))
}
