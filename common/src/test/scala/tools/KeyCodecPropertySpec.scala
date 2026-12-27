package tools

import org.bson.types.ObjectId
import org.bson.{BsonBoolean, BsonDateTime, BsonDouble, BsonInt32, BsonInt64, BsonNull, BsonObjectId, BsonString, BsonValue}
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties

/** The `_id` codecs of the keyed stores as rules over drawn keys: what a codec writes it reads back, an `_id` of another
 *  type is no key (`None`, never thrown), and a keyset scan's `_id` text gives back the very value, type included. */
class KeyCodecPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val genText: Gen[String] =
    Gen.choose(0, 10).flatMap(Gen.listOfN(_, Gen.oneOf("a", "Z", "0", " ", "\u001f", "|", "\"", "\\", "é", "日", "🎬", "{", "$"))).map(_.mkString)

  private val genLong: Gen[Long] = Gen.oneOf(Gen.choose(-1000L, 1000L), Gen.choose(Long.MinValue, Long.MaxValue), Gen.oneOf(0L, Long.MinValue, Long.MaxValue))

  private val genNonString: Gen[BsonValue] = Gen.oneOf(
    genLong.map(new BsonInt64(_)), Gen.choose(Int.MinValue, Int.MaxValue).map(new BsonInt32(_)),
    Gen.choose(-1e6, 1e6).map(new BsonDouble(_)), Gen.oneOf(true, false).map(new BsonBoolean(_)),
    genLong.map(new BsonDateTime(_)), Gen.const[BsonValue](BsonNull.VALUE), Gen.const[BsonValue](new BsonObjectId(new ObjectId("507f1f77bcf86cd799439011"))))

  private val genNonNumber: Gen[BsonValue] = Gen.oneOf(
    genText.map(new BsonString(_)), Gen.oneOf(true, false).map(new BsonBoolean(_)), Gen.const[BsonValue](BsonNull.VALUE))

  private val genId: Gen[BsonValue] = Gen.oneOf(genText.map[BsonValue](new BsonString(_)), genNonString)

  "the text codec" should "read back any key it wrote" in {
    forSeeded(genText)(k => KeyCodec.Text.key(KeyCodec.Text.id(k)) shouldBe Some(k))
  }

  it should "read a string `_id` as itself and any other type as no key" in {
    forSeeded(genText)(k => KeyCodec.Text.key(new BsonString(k)) shouldBe Some(k))
    forSeeded(genNonString)(id => KeyCodec.Text.key(id) shouldBe None)
  }

  "the number codec" should "read back any key it wrote, written as an Int64" in {
    forSeeded(genLong) { k =>
      KeyCodec.Number.id(k) shouldBe new BsonInt64(k)
      KeyCodec.Number.key(KeyCodec.Number.id(k)) shouldBe Some(k)
    }
  }

  it should "read an Int32 `_id` too and a non-number as no key" in {
    forSeeded(Gen.choose(Int.MinValue, Int.MaxValue))(k => KeyCodec.Number.key(new BsonInt32(k)) shouldBe Some(k.toLong))
    forSeeded(genNonNumber)(id => KeyCodec.Number.key(id) shouldBe None)
  }

  "a textual codec" should "read back what it wrote, and a text that is no key, or an `_id` that is no text, as no key" in {
    val codec = KeyCodec.textual[Int](_.toString, _.toIntOption)
    forSeeded(Gen.choose(Int.MinValue, Int.MaxValue))(k => codec.key(codec.id(k)) shouldBe Some(k))
    forSeeded(genText.suchThat(_.toIntOption.isEmpty))(t => codec.key(new BsonString(t)) shouldBe None)
    forSeeded(genNonString)(id => codec.key(id) shouldBe None)
  }

  "an _id carried as text between pages" should "come back as the very value, whatever its type" in {
    forSeeded(genId)(id => KeyCodec.value(KeyCodec.text(id)) shouldBe id)
  }

  it should "keep two `_id`s of different types apart" in {
    forSeeded(genLong.suchThat(l => l >= Int.MinValue && l <= Int.MaxValue)) { l =>
      KeyCodec.text(new BsonInt32(l.toInt)) should not be KeyCodec.text(new BsonInt64(l))
      KeyCodec.text(new BsonString(l.toString)) should not be KeyCodec.text(new BsonInt64(l))
    }
  }
}
