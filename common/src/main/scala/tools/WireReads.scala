package tools

import play.api.libs.json.*
import tools.Spaces.trimmed

/** Building blocks for the `Reads` of wire DTOs (the case classes mirroring a scraped JSON response).
 *  A scraped site's JSON is loosely typed, so the wire fields the old hand lookups read with `asOpt` decode
 *  to `None` on an absent, null or wrongly typed value instead of failing the whole body. */
object WireReads {

  /** The field as `A`, or `None` when it is absent, null or not an `A` (the `asOpt` reading). */
  def lenient[A: Reads](field: String): Reads[Option[A]] =
    (__ \ field).readNullable[A].orElse(Reads.pure(None))

  /** The field as `A` decoded from a JSON OBJECT only: `None` when it is absent, null, or any other JSON type
   *  (an `A` whose own fields are all lenient would otherwise decode from a string or an array as all-unknown). */
  def lenientObject[A: Reads](field: String): Reads[Option[A]] =
    (__ \ field).readNullable(using Reads.JsObjectReads.andThen(summon[Reads[A]])).orElse(Reads.pure(None))

  /** The value at a nested `path` as `A`, `None` when any step is absent, null or not an `A`. */
  def lenientAt[A: Reads](path: JsPath): Reads[Option[A]] =
    path.readNullable[A].orElse(Reads.pure(None))

  /** The array field `name` as `A`s only when EVERY element is an `A` (the `asOpt[Seq[A]]` reading), empty when it is absent, null, no array or has one element that is not. */
  def allOrEmpty[A: Reads](name: String): Reads[Seq[A]] =
    lenient[Seq[A]](name).map(_.getOrElse(Nil))

  /** The array at a nested `path` as `A`s (all of them or none, as `asOpt[Seq[A]]`), empty when any step is absent, null or no such array. */
  def seqAtOrEmpty[A: Reads](path: JsPath): Reads[Seq[A]] =
    lenientAt[Seq[A]](path).map(_.getOrElse(Nil))

  /** The array field `name` as `A`s, empty when it is absent, null or not an array (the field-named form of [[lenientSeq]]). */
  def lenientSeqOrEmpty[A: Reads](name: String): Reads[Seq[A]] =
    lenient[Seq[A]](name).map(_.getOrElse(Nil))

  /** A JSON array's elements that decode as `A`, a malformed element dropped on its own; not an array fails. */
  def lenientSeq[A: Reads]: Reads[Seq[A]] =
    Reads.JsArrayReads.map(_.value.toSeq.flatMap(_.asOpt[A]))

  /** Every value at the key `name`, at any depth of the body (the recursive `\\` search), that reads as `A`, in document order. */
  def everywhere[A: Reads](name: String): Reads[Seq[A]] =
    Reads(js => JsSuccess((JsPath \\ name)(js).flatMap(_.asOpt[A])))

  /** The array at a nested `path` as `A`s (a malformed element dropped on its own), empty when any step is absent, null or no array. */
  def lenientSeqAt[A: Reads](path: JsPath): Reads[Seq[A]] =
    path.readNullable(using lenientSeq[A]).orElse(Reads.pure(None)).map(_.getOrElse(Nil))

  /** The field as an array of `A` (malformed elements dropped), `None` when absent or not an array. */
  def lenientSeqField[A: Reads](field: String): Reads[Option[Seq[A]]] =
    (__ \ field).readNullable(using lenientSeq[A]).orElse(Reads.pure(None))

  /** A number the API sometimes sends as a string (`"2026"`) and sometimes as an int. */
  val intOrNumericString: Reads[Option[Int]] =
    Reads.StringReads.map(_.toIntOption).orElse(Reads.IntReads.map(Some(_))).orElse(Reads.pure(None))

  /** A whole number published as a JSON number (its whole part) or as numeric text, padding trimmed ("94", " 94"); an
   *  error for anything else. The schema.org `aggregateRating.ratingValue` and RT's `criticsScore.score` publish their
   *  percentage either way. */
  val numberOrText: Reads[Int] = Reads {
    case JsString(text)  => text.trimmed.toIntOption.fold[JsResult[Int]](JsError("error.expected.numerictext"))(JsSuccess(_))
    case JsNumber(value) => JsSuccess(value.toInt)
    case _               => JsError("error.expected.jsnumber")
  }

  def lenientIntOrString(field: String): Reads[Option[Int]] =
    (__ \ field).readNullable(using intOrNumericString).map(_.flatten).orElse(Reads.pure(None))

  /** The string field, trimmed; `None` when absent, not a string, or blank (the `JsonScalars.text` reading). */
  def trimmedText(field: String): Reads[Option[String]] =
    lenient[String](field).map(_.map(_.trimmed).filter(_.nonEmpty))

  // Name-based reads for the shared platform feeds (Vue, Cineamo): every one succeeds on any JSON; a value that is no
  // object has no fields.

  private def inArray[T](name: String)(read: Seq[JsValue] => T): Reads[Option[T]] =
    Reads(js => JsSuccess((JsPath \ name).asSingleJson(js).asOpt[JsArray].map(array => read(array.value.toSeq))))

  /** The field's array, each element that reads as a `T`, in order; empty when it is missing or no array. */
  def items[T: Reads](name: String): Reads[Seq[T]] = inArray(name)(_.flatMap(_.asOpt[T])).map(_.getOrElse(Nil))

  /** The field's list of named things (`[{"name": "Dramat"}, "Comedy"]`): each item's non-empty `name`, or the item
   *  itself when it is a bare string; empty when the list is missing. */
  def names(name: String): Reads[Seq[String]] =
    inArray(name)(_.flatMap(item => (JsPath \ "name").asSingleJson(item).asOpt[String].orElse(item.asOpt[String])).filter(_.nonEmpty))
      .map(_.getOrElse(Nil))

  /** [[names]] for a list holding only named objects: a bare string in it is no name. */
  def objectNames(name: String): Reads[Seq[String]] =
    inArray(name)(_.flatMap(item => (JsPath \ "name").asSingleJson(item).asOpt[String]).filter(_.nonEmpty)).map(_.getOrElse(Nil))

  private def commaSeparated(text: String): Seq[String] = text.split(",").iterator.map(_.trimmed).filter(_.nonEmpty).toSeq

  /** The field's one comma-separated string ("Joel Coen, Ethan Coen") as its trimmed items; empty when it is missing or no string. */
  def commaItems(name: String): Reads[Seq[String]] =
    lenient[String](name).map(_.filter(_.nonEmpty).toSeq.flatMap(commaSeparated))

  /** The field's array's FIRST element as a `T`; none when it is missing, no array, empty or its first is no `T`. */
  def firstOf[T: Reads](name: String): Reads[Option[T]] =
    inArray(name)(_.headOption.flatMap(_.asOpt[T])).map(_.flatten)

  /** A JSON object's entries in the body's order, each value as an `A` (an entry whose value is no `A` dropped); not an object fails. */
  def entries[A: Reads]: Reads[Seq[(String, A)]] =
    Reads.JsObjectReads.map(_.fields.toSeq.flatMap((key, value) => value.asOpt[A].map(key -> _)))

  /** The object field `field`'s entries in the body's order, each value as an `A`; empty when it is absent, null or no object. */
  def entriesOrEmpty[A: Reads](field: String): Reads[Seq[(String, A)]] =
    (__ \ field).readNullable(using entries[A]).orElse(Reads.pure(None)).map(_.getOrElse(Nil))

  /** A schema.org list field, one string or an array of them: the trimmed non-blank strings (a non-string element dropped),
   *  empty when the field is absent or any other type. */
  def trimmedStrings(field: String): Reads[Seq[String]] =
    (__ \ field).readNullable(using lenientSeq[String].orElse(Reads.StringReads.map(Seq(_)))).orElse(Reads.pure(None))
      .map(_.getOrElse(Nil).map(_.trimmed).filter(_.nonEmpty))

  /** The string at a nested `path`, trimmed; `None` when absent, not a string, or blank. */
  def trimmedTextAt(path: JsPath): Reads[Option[String]] =
    lenientAt[String](path).map(_.map(_.trimmed).filter(_.nonEmpty))

  /** The value at the top-level key `name` exactly as the body holds it (a JSON null kept), `None` when the key is absent
   *  or the body is no object: for a block handed whole to a reader of its own. */
  def present(name: String): Reads[Option[JsValue]] =
    Reads(js => JsSuccess((JsPath \ name).asSingleJson(js).toOption))

  /** Whether the body holds the top-level key `name`, whatever its value (a JSON null included); false for a body that is no object. */
  def holds(name: String): Reads[Boolean] = present(name).map(_.isDefined)

  /** The value at the top-level key `name` as an `A` whenever the body holds the key, whatever its value (a JSON null
   *  included) handed to `A`'s `Reads`; `None` only when the key is absent or the body is no object. */
  def presentAs[A: Reads](name: String): Reads[Option[A]] =
    Reads(js => (JsPath \ name).asSingleJson(js).toOption.fold[JsResult[Option[A]]](JsSuccess(None))(_.validate[A].map(Some(_))))

  /** The keys of `names` the body holds, each with its value as it stands (a JSON null kept), in `names`' order: a cut-down copy of a body. */
  def presentAll(names: Seq[String]): Reads[Seq[(String, JsValue)]] =
    Reads(js => JsSuccess(names.flatMap(name => (JsPath \ name).asSingleJson(js).toOption.map(name -> _))))
}
