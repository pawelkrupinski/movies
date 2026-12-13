package services.cinemas.common

import play.api.libs.json.*

/** Building blocks for the `Reads` of wire DTOs (the case classes mirroring a scraped JSON response).
 *  A scraped site's JSON is loosely typed, so the wire fields the old hand lookups read with `asOpt` decode
 *  to `None` on an absent, null or wrongly typed value instead of failing the whole body. */
object WireReads {

  /** The field as `A`, or `None` when it is absent, null or not an `A` (the `asOpt` reading). */
  def lenient[A: Reads](field: String): Reads[Option[A]] =
    (__ \ field).readNullable[A].orElse(Reads.pure(None))

  /** The value at a nested `path` as `A`, `None` when any step is absent, null or not an `A`. */
  def lenientAt[A: Reads](path: JsPath): Reads[Option[A]] =
    path.readNullable[A].orElse(Reads.pure(None))

  /** A JSON array's elements that decode as `A`, a malformed element dropped on its own; not an array fails. */
  def lenientSeq[A: Reads]: Reads[Seq[A]] =
    Reads.JsArrayReads.map(_.value.toSeq.flatMap(_.asOpt[A]))

  /** The field as an array of `A` (malformed elements dropped), `None` when absent or not an array. */
  def lenientSeqField[A: Reads](field: String): Reads[Option[Seq[A]]] =
    (__ \ field).readNullable(using lenientSeq[A]).orElse(Reads.pure(None))

  /** A number the API sometimes sends as a string (`"2026"`) and sometimes as an int. */
  val intOrNumericString: Reads[Option[Int]] =
    Reads.StringReads.map(_.toIntOption).orElse(Reads.IntReads.map(Some(_))).orElse(Reads.pure(None))

  def lenientIntOrString(field: String): Reads[Option[Int]] =
    (__ \ field).readNullable(using intOrNumericString).map(_.flatten).orElse(Reads.pure(None))

  /** The string field, trimmed; `None` when absent, not a string, or blank (the `JsonScalars.text` reading). */
  def trimmedText(field: String): Reads[Option[String]] =
    lenient[String](field).map(_.map(_.trim).filter(_.nonEmpty))
}
