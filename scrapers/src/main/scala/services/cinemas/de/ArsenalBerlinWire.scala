package services.cinemas.de

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import _root_.tools.WireReads.{allOrEmpty, lenientAt, lenientObject, lenientSeqAt, trimmedText}

/** The wire shape of Arsenal Berlin's calendar search answer (`api/v1/search/calendar`), as the site sends it. Every field
 *  the client tolerates the absence of is an `Option` or an empty list; the mapping to screenings is
 *  [[ArsenalBerlinClient]]'s. */
object ArsenalBerlinWire {

  /** `content.colPos0[0].content.data.documents`: the page count of the pagination and the screenings found. */
  final case class Documents(numberOfPages: Option[Int], results: Seq[Result])

  /** One screening. `location` lists its rooms and `movieTitles` the films it shows (several: a shared programme). */
  final case class Result(title: Option[String], location: Seq[String], dateText: Option[String], movieTitles: Seq[String], director: Option[String],
                          country: Option[String], year: Option[String], playingTime: Option[String], languageVersion: Option[String],
                          salesUrl: Option[String], url: Option[String], imageSrc: Option[String])

  private final case class Image(src: Option[String])

  private given Reads[Image] = trimmedText("src").map(Image(_))

  private given Reads[Result] = (
    trimmedText("title") and allOrEmpty[String]("location") and trimmedText("dateText") and allOrEmpty[String]("movieTitles") and trimmedText("director") and
      trimmedText("country") and trimmedText("year") and trimmedText("playingTime") and trimmedText("languageVersion") and trimmedText("salesUrl") and
      trimmedText("url") and lenientObject[Image]("image").map(_.flatMap(_.src))
  )(Result.apply)

  private given Reads[Documents] = (
    lenientAt[Int](__ \ "pagination" \ "numberOfPages") and lenientSeqAt[Result](__ \ "list" \ "results")
  )(Documents.apply)

  /** The documents of a calendar page; empty (no page count) when the body holds none. */
  val documentsReads: Reads[Documents] =
    lenientAt[Documents]((__ \ "content" \ "colPos0")(0) \ "content" \ "data" \ "documents").map(_.getOrElse(Documents(None, Nil)))
}
