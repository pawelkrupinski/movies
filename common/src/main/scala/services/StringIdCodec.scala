package services

import org.bson.codecs.{Codec, DecoderContext, EncoderContext}
import org.bson.{BsonReader, BsonWriter}

/** A typed id's BSON codec (CLAUDE.md, "Typed ids, not strings"): the raw string the id wraps, so a typed field of a
 *  macro-written document is written and read exactly as the String it replaced. A registry lists it ahead of its macro
 *  codecs, which look a field's codec up by its class. */
final class StringIdCodec[A](idClass: Class[A], wrap: String => A, unwrap: A => String) extends Codec[A] {
  override def getEncoderClass: Class[A] = idClass
  override def encode(w: BsonWriter, id: A, c: EncoderContext): Unit = w.writeString(unwrap(id))
  override def decode(r: BsonReader, c: DecoderContext): A = wrap(r.readString())
}
