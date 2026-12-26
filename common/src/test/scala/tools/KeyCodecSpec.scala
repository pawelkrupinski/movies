package tools

import org.bson.{BsonDocument, BsonDocumentReader, BsonInt32, BsonInt64, BsonString, BsonValue}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The `_id` codecs of the keyed stores, and the BSON reads the hand-written decoders share. */
class KeyCodecSpec extends AnyFlatSpec with Matchers {

  "the text codec" should "write a key as a string and read back only a string" in {
    KeyCodec.Text.id("a") shouldBe new BsonString("a")
    KeyCodec.Text.key(new BsonString("a")) shouldBe Some("a")
    KeyCodec.Text.key(new BsonInt32(1)) shouldBe None
  }

  "the number codec" should "write a key as an Int64 and read back any BSON number" in {
    KeyCodec.Number.id(7L) shouldBe new BsonInt64(7)
    KeyCodec.Number.key(new BsonInt64(7)) shouldBe Some(7L)
    KeyCodec.Number.key(new BsonInt32(7)) shouldBe Some(7L)
    KeyCodec.Number.key(new BsonString("7")) shouldBe None
  }

  "a textual codec" should "write by the function and read back by the other, a malformed text no key" in {
    val codec = KeyCodec.textual[Int](_.toString, _.toIntOption)
    codec.id(5) shouldBe new BsonString("5")
    codec.key(new BsonString("5")) shouldBe Some(5)
    codec.key(new BsonString("five")) shouldBe None
    codec.key(new BsonInt32(5)) shouldBe None
  }

  "an _id carried as text between pages" should "come back as the very value, whatever its type" in {
    Seq[BsonValue](new BsonString("a"), new BsonInt32(3), new BsonInt64(3)).foreach { id =>
      KeyCodec.value(KeyCodec.text(id)) shouldBe id
    }
    KeyCodec.text(new BsonInt32(3)) should not be KeyCodec.text(new BsonInt64(3))
  }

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
    the[org.bson.codecs.configuration.CodecConfigurationException] thrownBy BsonReads.missingRequired("film", "id-1") should
      have message "film id-1: a required field is missing"
    the[org.bson.codecs.configuration.CodecConfigurationException] thrownBy BsonReads.missingRequired("film", null) should
      have message "film ?: a required field is missing"
  }
}
