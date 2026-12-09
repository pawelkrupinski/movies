package services.identity.vocabulary

import scala.jdk.CollectionConverters.*

import models.ListingKey
import org.mongodb.scala.bson.{BsonArray, BsonDocument, BsonInt32, BsonNull, BsonString, BsonValue}

/** A [[ListingKey]] as a BSON subdocument — the one encoding every identity collection
 *  (`identity_pins`, `identity_model_families`, `identity_traces`) stores a listing in. */
object ListingKeyBson {

  def encode(k: ListingKey): BsonDocument = k match {
    case ListingKey.Native(venue, page, raw) =>
      new BsonDocument().append("venue", BsonString(venue)).append("page", BsonString(page)).append("rawTitle", BsonString(raw))
    case ListingKey.Published(venue, raw, year, directors) =>
      new BsonDocument().append("venue", BsonString(venue)).append("rawTitle", BsonString(raw))
        .append("year", year.fold[BsonValue](BsonNull())(BsonInt32(_)))
        .append("directors", BsonArray.fromIterable(directors.map(BsonString(_))))
  }

  def decode(d: BsonDocument): ListingKey = read(new org.bson.BsonDocumentReader(d))

  /** The key the reader is at, read field by field (see [[BsonFields]]). */
  def read(reader: org.bson.BsonReader): ListingKey = {
    var venue, page, raw: Option[String] = None
    var year: Option[Int]                = None
    var directors: Option[Seq[String]]   = None
    BsonFields.document(reader) {
      case "venue"     => venue = Some(reader.readString())
      case "page"      => page = Some(reader.readString())
      case "rawTitle"  => raw = Some(reader.readString())
      case "year"      => year = BsonFields.when(reader, org.bson.BsonType.INT32)(reader.readInt32())
      case "directors" => directors = Some(BsonFields.strings(reader))
      case _           => reader.skipValue()
    }
    val (named, titled) = (BsonFields.required(venue, "venue"), BsonFields.required(raw, "rawTitle"))
    page.fold[ListingKey](ListingKey.Published(named, titled, year, BsonFields.required(directors, "directors")))(ListingKey.Native(named, _, titled))
  }

  def encodeAll(keys: Iterable[ListingKey]): BsonArray = BsonArray.fromIterable(keys.map(encode))

  def decodeAll(a: BsonArray): Seq[ListingKey] = a.getValues.asScala.toSeq.map(v => decode(v.asDocument))
}
