package tools

import org.bson.{BsonDocument, BsonDocumentReader}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The BSON reads the hand-written decoders share (the `_id` codecs are `KeyCodecPropertySpec`'s). */
class KeyCodecSpec extends AnyFlatSpec with Matchers {

  private def reader(json: String) = {
    val r = new BsonDocumentReader(BsonDocument.parse(json))
    r.readStartDocument(); r.readName("v")
    r
  }

  "the BSON reads" should "read an optional string, a list of strings, and name a missing required field" in {
    BsonReads.optionalString(reader("""{"v": "x"}""")) shouldBe Some("x")
    BsonReads.optionalString(reader("""{"v": null}""")) shouldBe None
    BsonReads.strings(reader("""{"v": ["a", "b"]}""")) shouldBe List("a", "b")
    BsonReads.strings(reader("""{"v": []}""")) shouldBe Nil
    the[org.bson.codecs.configuration.CodecConfigurationException] thrownBy BsonReads.missingRequired("film", Some("id-1")) should
      have message "film id-1: a required field is missing"
    the[org.bson.codecs.configuration.CodecConfigurationException] thrownBy BsonReads.missingRequired("film", None) should
      have message "film ?: a required field is missing"
  }
}
