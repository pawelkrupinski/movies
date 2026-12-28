package services.enrichment

import _root_.tools.WireReads.{lenient, lenientSeqOrEmpty}
import models.ImdbId
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/**
 * The shapes of OMDb's answers, as the wire sends them: every field optional (an absent, null or mistyped one is
 * unknown, see [[tools.WireReads]]). [[OMDbClient]] maps them to its own values.
 */
object OmdbWire {

  /** The status every answer carries: `{"Response":"True"}`, or `{"Response":"False","Error":"Movie not found!"}`. */
  final case class Envelope(response: Option[String], error: Option[String])
  /** One answer: its envelope, and the record or search it carries beside it in the same object. */
  final case class Answer[W](envelope: Envelope, body: W)

  /** A title search's hit: its IMDb id. */
  final case class SearchHit(imdbId: Option[ImdbId])

  /** A title search's answer. */
  final case class Search(hits: Seq[SearchHit])

  /** A movie record (`?t=` / `?i=`): `Year` is text ("2022", "2011–2019"), `Director` a comma list ("N/A" for none). */
  final case class Record(response: Option[String], imdbId: Option[ImdbId], title: Option[String], year: Option[String],
                          director: Option[String])

  private given Reads[ImdbId] = Reads.of[String].map(ImdbId(_))

  given Reads[Envelope]  = (lenient[String]("Response") and lenient[String]("Error"))(Envelope.apply)
  given [W: Reads] => Reads[Answer[W]] = (Reads.of[Envelope] and Reads.of[W])(Answer.apply[W])
  given Reads[SearchHit] = lenient[ImdbId]("imdbID").map(SearchHit.apply)
  given Reads[Search]    = lenientSeqOrEmpty[SearchHit]("Search").map(Search.apply)
  given Reads[Record]    = (lenient[String]("Response") and lenient[ImdbId]("imdbID") and lenient[String]("Title") and
    lenient[String]("Year") and lenient[String]("Director"))(Record.apply)
}
