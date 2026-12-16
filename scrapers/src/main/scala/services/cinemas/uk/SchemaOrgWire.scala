package services.cinemas.uk

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{lenient, lenientAt, lenientSeqOrEmpty}

/** The wire shapes of the schema.org JSON-LD nodes a UK venue's own site prints ([[tools.JsonLdNodes]] finds them): the `Movie` of a film page
 *  ([[CinesyncParser]], [[HolyheadCinemaParser]]), a `ScreeningEvent` of it and the category page's `Event` ([[TivoliWimborneParser]]). Every field is
 *  optional and read as published (untrimmed): an absent, null or mistyped one is unknown, a list one empty, so any object decodes; the mappings are the parsers'. */
object SchemaOrgWire {

  /** A credit or country entry: its `name`. */
  final case class Named(name: Option[String])

  /** The `Movie` node: the fields either venue reads; `image` is one URL (`imageUrl`) or a list of them (`imageUrls`, none when it is no list of strings). */
  final case class MovieNode(
      name: Option[String], duration: Option[String], datePublished: Option[String], description: Option[String], contentRating: Option[String],
      imageUrl: Option[String], imageUrls: Option[Seq[String]], genre: Seq[String], countryOfOrigin: Seq[Named], actor: Seq[Named], director: Seq[Named],
      trailerUrl: Option[String])

  /** A `ScreeningEvent`: its start instant, its name (ending in the room) and its offer's booking page. */
  final case class ScreeningNode(startDate: Option[String], name: Option[String], bookingUrl: Option[String])

  /** An `Event` of a category page. */
  final case class EventNode(name: Option[String], url: Option[String], startDate: Option[String], endDate: Option[String], image: Option[String])

  given Reads[Named] = lenient[String]("name").map(Named(_))

  given Reads[MovieNode] =
    (lenient[String]("name") and lenient[String]("duration") and lenient[String]("datePublished") and lenient[String]("description") and lenient[String]("contentRating") and
      lenient[String]("image") and lenient[Seq[String]]("image") and lenientSeqOrEmpty[String]("genre") and lenientSeqOrEmpty[Named]("countryOfOrigin") and
      lenientSeqOrEmpty[Named]("actor") and lenientSeqOrEmpty[Named]("director") and lenientAt[String](__ \ "trailer" \ "contentUrl"))(MovieNode.apply)

  given Reads[ScreeningNode] =
    (lenient[String]("startDate") and lenient[String]("name") and lenientAt[String](__ \ "offers" \ "url"))(ScreeningNode.apply)

  given Reads[EventNode] =
    (lenient[String]("name") and lenient[String]("url") and lenient[String]("startDate") and lenient[String]("endDate") and lenient[String]("image"))(EventNode.apply)
}
