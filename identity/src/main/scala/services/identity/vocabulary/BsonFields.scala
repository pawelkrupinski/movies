package services.identity.vocabulary

import models.TmdbId
import scala.jdk.CollectionConverters.*

import org.bson.{BsonDocument, BsonInvalidOperationException, BsonReader, BsonType, BsonValue}
import tools.DriverEquality.given

/** Reading a stored identity document field by field off a [[BsonReader]] — the wire bytes of a reply, or a
 *  `BsonDocumentReader` over a document in hand — straight into the model's types, with no tree of maps between:
 *  decoded as `BsonDocument`s first, a US take-up's families were ~400k maps and ~1M key strings, all garbage the
 *  moment the families were built from them. And the few readers of one field of a `BsonDocument` already in hand
 *  that the identity stores share. */
private[services] object BsonFields {
  /** The fields of the document the reader is at: `field` reads each value by name, or skips it. */
  def document(reader: BsonReader)(field: String => Unit): Unit = {
    reader.readStartDocument()
    while reader.readBsonType() != BsonType.END_OF_DOCUMENT do field(reader.readName())
    reader.readEndDocument()
  }

  /** The elements of the array the reader is at, each read by `element`. */
  def array(reader: BsonReader)(element: => Unit): Unit = {
    reader.readStartArray()
    while reader.readBsonType() != BsonType.END_OF_DOCUMENT do element
    reader.readEndArray()
  }

  /** The elements of a listing-keyed array the reader is at, stored flat or split into buckets of arrays
   *  ([[services.identity.MongoIdentityModelStore.bucketed]]); true when it was bucketed. */
  def bucketed(reader: BsonReader)(element: => Unit): Boolean = {
    reader.readStartArray()
    val split = bucketsFrom(reader, element, split = false)
    reader.readEndArray()
    split
  }

  /** The rest of [[bucketed]]'s array, each element or bucket read by `element`: true when a bucket was met, or `split`. */
  @scala.annotation.tailrec
  private def bucketsFrom(reader: BsonReader, element: => Unit, split: Boolean): Boolean =
    if reader.readBsonType() == BsonType.END_OF_DOCUMENT then split
    else if reader.getCurrentBsonType == BsonType.ARRAY then { array(reader)(element); bucketsFrom(reader, element, split = true) }
    else { element; bucketsFrom(reader, element, split) }

  def strings(reader: BsonReader): Vector[String] = { val all = Vector.newBuilder[String]; array(reader)(all += reader.readString()); all.result() }
  def stringSet(reader: BsonReader): Set[String]  = { val all = Set.newBuilder[String]; array(reader)(all += reader.readString()); all.result() }
  def filmSet(reader: BsonReader): Set[TmdbId]    = { val all = Set.newBuilder[TmdbId]; array(reader)(all += TmdbId(reader.readInt32())); all.result() }

  /** A number stored as any BSON number: a copier that round-trips through JavaScript numbers (mongosh, the local
   *  mirror) writes a whole-number double such as 1.0 back as an Int32. */
  def number(reader: BsonReader, name: String): java.lang.Double = reader.getCurrentBsonType match {
    case BsonType.DOUBLE     => reader.readDouble()
    case BsonType.INT32      => reader.readInt32().toDouble
    case BsonType.INT64      => reader.readInt64().toDouble
    case BsonType.DECIMAL128 => reader.readDecimal128().doubleValue
    case other               => throw new BsonInvalidOperationException(s"$name: expected a number, found $other")
  }

  /** The value when it is of `kind`, else none — the value skipped. */
  def when[A](reader: BsonReader, kind: BsonType)(read: => A): Option[A] =
    if reader.getCurrentBsonType == kind then Some(read) else { reader.skipValue(); None }

  /** `value`, which a document must hold: absent, it is no document of this kind. */
  def required[A](value: Option[A], name: String): A =
    value.getOrElse(throw new BsonInvalidOperationException(s"no '$name' field"))

  // ── a field of a document already in hand ──────────────────────────────────────────

  /** `value` when it is an Int64 (a stamp, a digest), else none — absent (`null`) included. */
  def int64(value: BsonValue): Option[Long] = Option(value).filter(_.isInt64).map(_.asInt64.getValue)

  /** `d`'s array under `name`, element by element; none when it holds no array there. */
  def elementsOf(d: BsonDocument, name: String): Seq[BsonValue] =
    Option(d.get(name)).filter(_.isArray).toSeq.flatMap(_.asArray.getValues.asScala)
  /** `d`'s array of documents under `name`; none when it holds no array there. */
  def documentsOf(d: BsonDocument, name: String): Seq[BsonDocument] = elementsOf(d, name).map(_.asDocument)
  /** An array of strings, which `value` must be. */
  def stringsOf(value: BsonValue): Seq[String] = value.asArray.getValues.asScala.toSeq.map(_.asString.getValue)
  /** `d`'s array of strings under `name`; none when it holds no array there. */
  def stringsOf(d: BsonDocument, name: String): Seq[String] = elementsOf(d, name).map(_.asString.getValue)
  /** An array of Int32s, which `value` must be. */
  def intsOf(value: BsonValue): Seq[Int] = value.asArray.getValues.asScala.toSeq.map(_.asInt32.getValue)
}
