package tools

import tools.DriverEquality.given

import org.bson.{BsonReader, BsonType}

/** The BSON reads the hand-written decoders share. Stateless. */
object BsonReads {
  /** Fail the decode of the `what` row `id`: a required field is missing. */
  def missingRequired(what: String, id: Option[String]): Nothing =
    throw new org.bson.codecs.configuration.CodecConfigurationException(s"$what ${id.getOrElse("?")}: a required field is missing")

  def optionalString(r: BsonReader): Option[String] =
    if r.getCurrentBsonType == BsonType.NULL then { r.readNull(); None } else Some(r.readString())

  def strings(r: BsonReader): List[String] = {
    val out = List.newBuilder[String]
    r.readStartArray()
    while r.readBsonType() != BsonType.END_OF_DOCUMENT do out += r.readString()
    r.readEndArray()
    out.result()
  }
}
