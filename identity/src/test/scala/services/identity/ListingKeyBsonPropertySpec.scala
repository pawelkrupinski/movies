package services.identity

import models.ListingKey
import org.bson.{BsonDocument, BsonInt64, BsonString}
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties
import services.identity.vocabulary.ListingKeyBson

import scala.jdk.CollectionConverters.*

/** The one BSON encoding of a listing key, as rules over drawn keys: both shapes read back as written, from the document
 *  and from the bytes the driver writes, a Native key never read as a Published one, an unknown field skipped, and a
 *  key missing a required field refused by name. Text varies over accents, CJK, emoji, a no-break space, quotes and a
 *  backslash; the year over none, negative, zero and the Int range; the directors over none to three. */
class ListingKeyBsonPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val genText: Gen[String] =
    Gen.choose(0, 8).flatMap(Gen.listOfN(_, Gen.oneOf("a", "Z", "0", " ", "\u00a0", "|", "\"", "\\", "é", "ł", "日", "🎬", "$"))).map(_.mkString)

  private val genNative: Gen[ListingKey] = for { v <- genText; p <- genText; r <- genText } yield ListingKey.Native(v, p, r)

  private val genPublished: Gen[ListingKey] = for {
    v <- genText; r <- genText
    y <- Gen.option(Gen.oneOf(Gen.choose(Int.MinValue, Int.MaxValue), Gen.oneOf(0, -1, 1999, Int.MaxValue)))
    ds <- Gen.choose(0, 3).flatMap(Gen.listOfN(_, genText))
  } yield ListingKey.Published(v, r, y, ds)

  private val genKey: Gen[ListingKey] = Gen.oneOf(genNative, genPublished)

  "a listing key" should "read back as written, from the document and from the bytes the driver writes" in {
    forSeeded(genKey) { key =>
      ListingKeyBson.decode(ListingKeyBson.encode(key)) shouldBe key
      val raw = new org.bson.RawBsonDocument(ListingKeyBson.encode(key), new org.bson.codecs.BsonDocumentCodec())
      ListingKeyBson.decode(raw.toBsonDocument) shouldBe key
    }
  }

  it should "be written with a page only when it is a Native key, and a year field only when Published" in {
    forSeeded(genKey) { key =>
      val d = ListingKeyBson.encode(key)
      d.containsKey("page") shouldBe key.isInstanceOf[ListingKey.Native]
      d.containsKey("directors") shouldBe key.isInstanceOf[ListingKey.Published]
      d.getString("venue").getValue shouldBe key.venue
      d.getString("rawTitle").getValue shouldBe key.rawTitle
    }
  }

  it should "read back a list of keys in order" in {
    forSeeded(Gen.listOf(genKey)) { keys =>
      ListingKeyBson.decodeAll(ListingKeyBson.encodeAll(keys)) shouldBe keys
    }
  }

  it should "skip a field it does not know, wherever it sits" in {
    forSeeded(Gen.zip(genKey, genText)) { case (key, extra) =>
      val written = ListingKeyBson.encode(key)
      val padded  = new BsonDocument("zzz", new BsonString(extra)).append("nested", new BsonDocument("a", new BsonInt64(1L)))
      written.asScala.foreach { case (name, value) => padded.append(name, value) }
      padded.append("tail", new org.bson.BsonArray())
      ListingKeyBson.decode(padded) shouldBe key
    }
  }

  it should "refuse a key without its venue or raw title, naming the field" in {
    forSeeded(genKey) { key =>
      Seq("venue", "rawTitle").foreach { field =>
        val broken = ListingKeyBson.encode(key); broken.remove(field)
        val thrown = intercept[Exception](ListingKeyBson.decode(broken))
        thrown.getMessage should include(field)
      }
    }
  }
}
