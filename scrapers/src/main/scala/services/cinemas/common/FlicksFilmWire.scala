package services.cinemas.common

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import tools.WireReads

/** The wire shape of a Flicks film page's schema.org `Movie` block, read apart from the domain: [[FlicksFilmPage]] maps it to a
 *  `FilmDetail`. Lenient as [[WireReads]] says: a missing or oddly typed field is none (a list field, empty). */
private[common] object FlicksFilmWire {
  private[common] final case class FlicksMovie(
      name: Option[String], dateCreated: Option[String], description: Option[String], actor: Seq[String], director: Seq[String],
      duration: Option[String], countryOfOrigin: Option[String], genre: Seq[String], trailerUrl: Option[String])

  private[common] given Reads[FlicksMovie] = (
    WireReads.trimmedText("name") and WireReads.trimmedText("dateCreated") and WireReads.trimmedText("description") and
    WireReads.trimmedStrings("actor") and WireReads.trimmedStrings("director") and WireReads.trimmedText("duration") and
    WireReads.trimmedText("countryOfOrigin") and WireReads.trimmedStrings("genre") and
    WireReads.trimmedTextAt(__ \ "trailer" \ "url"))(FlicksMovie.apply)

  def movie(node: JsValue): Option[FlicksMovie] = node.asOpt[FlicksMovie]
}
