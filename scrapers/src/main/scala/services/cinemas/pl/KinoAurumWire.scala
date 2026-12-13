package services.cinemas.pl

import play.api.libs.functional.syntax.*
import play.api.libs.json.*
import services.cinemas.common.WireReads.{lenientAt, lenientSeq, lenientSeqField, trimmedTextAt}

/** The wire shapes of Kino Aurum's Firestore `seanse` collection: every value sits in a typed wrapper (`{"stringValue": ...}`).
 *  The mapping to screenings is `KinoAurumClient`'s. */
object KinoAurumWire {

  /** The collection: its documents (a malformed one dropped on its own). */
  final case class Collection(documents: Seq[Document])

  /** One screening: `film_tytul`, `data` ("YYYY-MM-DD"), `godzina` ("HH:MM"), `sala` and the `typ` labels. */
  final case class Document(title: Option[String], date: Option[String], time: Option[String], hall: Option[String], types: Seq[String])

  private final case class Label(value: Option[String])

  private given Reads[Label] = trimmedTextAt(__ \ "stringValue").map(Label(_))

  private def field(name: String): JsPath = __ \ "fields" \ name \ "stringValue"

  private given Reads[Document] = (
    trimmedTextAt(field("film_tytul")) and lenientAt[String](field("data")) and lenientAt[String](field("godzina")) and
      trimmedTextAt(field("sala")) and
      lenientAt[Seq[Label]](__ \ "fields" \ "typ" \ "arrayValue" \ "values")(using lenientSeq[Label]).map(_.toSeq.flatten.flatMap(_.value))
  )(Document.apply)

  given Reads[Collection] = lenientSeqField[Document]("documents").map(documents => Collection(documents.getOrElse(Seq.empty)))
}
