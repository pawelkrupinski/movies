package services.identity.vocabulary

import org.bson.types.Decimal128
import org.bson.{BsonArray, BsonDecimal128, BsonDocument, BsonDocumentReader, BsonDouble, BsonInt32, BsonInt64, BsonInvalidOperationException, BsonString, BsonType}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The readers the identity stores share, over documents in hand: numbers whatever BSON type a copier wrote them as, the fields a document must hold. */
class BsonFieldsSpec extends AnyFlatSpec with Matchers {
  private def numberOf(value: org.bson.BsonValue): Double = {
    val reader = new BsonDocumentReader(new BsonDocument("n", value))
    reader.readStartDocument(); reader.readBsonType(); reader.readName()
    BsonFields.number(reader, "n")
  }

  "a stored number" should "read as a double whichever BSON number it was written as" in {
    Seq[org.bson.BsonValue](new BsonDouble(1.5), new BsonInt32(2), new BsonInt64(3L), new BsonDecimal128(Decimal128.parse("4.5"))).map(numberOf) shouldBe
      Seq(1.5, 2.0, 3.0, 4.5)
  }

  it should "name the field and the type it found when it is no number" in {
    val thrown = the[BsonInvalidOperationException] thrownBy numberOf(new BsonString("x"))
    thrown.getMessage shouldBe s"n: expected a number, found ${BsonType.STRING}"
  }

  "a document's field" should "be required, an Int64 only when it is one, and its arrays empty when absent or no array" in {
    BsonFields.required(Some(1), "f") shouldBe 1
    (the[BsonInvalidOperationException] thrownBy BsonFields.required(None, "f")).getMessage shouldBe "no 'f' field"
    BsonFields.int64(new BsonInt64(9L)) shouldBe Some(9L)
    BsonFields.int64(new BsonInt32(9)) shouldBe None
    BsonFields.int64(null) shouldBe None
    val doc = new BsonDocument("docs", new BsonArray(java.util.Arrays.asList(new BsonDocument("a", new BsonInt32(1))))).append("text", new BsonString("no"))
    BsonFields.documentsOf(doc, "docs").map(_.getInt32("a").getValue) shouldBe Seq(1)
    BsonFields.documentsOf(doc, "text") shouldBe empty
    BsonFields.documentsOf(doc, "absent") shouldBe empty
  }
}
