package services.enrichment

import _root_.tools.WireReads.lenient
import play.api.libs.functional.syntax.*
import play.api.libs.json.*

/** The shape of Cinemeta's search catalogue, as the wire sends it: every field optional (see [[tools.WireReads]]). */
object CinemetaWire {

  /** One catalogue entry: its `tt…` id, name and `releaseInfo` (a year or a range, as text). */
  final case class Meta(id: Option[String], name: Option[String], releaseInfo: Option[String])

  /** The catalogue's answer; `metas` is `None` when the document has none (not the catalogue answering). */
  final case class Catalogue(metas: Option[Seq[Meta]])

  given Reads[Meta]      = (lenient[String]("id") and lenient[String]("name") and lenient[String]("releaseInfo"))(Meta.apply)
  given Reads[Catalogue] = lenient[Seq[Meta]]("metas").map(Catalogue.apply)
}
