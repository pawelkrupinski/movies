package tools

import org.bson.{BsonBoolean, BsonDocument, BsonInt32, BsonInt64, BsonString}
import org.mongodb.scala.model.IndexOptions
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class IndexSettlementSpec extends AnyFlatSpec with Matchers {
  import IndexSettlement.*

  private def index(name: String, extra: (String, org.bson.BsonValue)*) = {
    val doc = new BsonDocument("v", new BsonInt32(2)).append("key", new BsonDocument("key", new BsonInt32(1))).append("name", new BsonString(name))
    extra.foreach { case (k, v) => doc.append(k, v) }
    doc
  }
  private def settled(existing: BsonDocument, options: IndexOptions) = settle(existing, "key_1", options, "db.movies", "test")

  "settle" should "keep an index that already is the wanted one" in {
    settled(index("key_1"), new IndexOptions()) shouldBe Keep
    settled(index("key_1", "unique" -> BsonBoolean.TRUE), new IndexOptions().unique(true)) shouldBe Keep
  }

  it should "convert a plain index in place where unique is wanted" in {
    settled(index("key_1"), new IndexOptions().unique(true)) shouldBe Convert("key_1")
  }

  it should "refuse a unique index where a plain one is wanted, saying so in full" in {
    val existing = index("key_1", "unique" -> BsonBoolean.TRUE)
    val reason   = s"the existing index ${existing.toJson} is unique and a plain one is wanted"
    settled(existing, new IndexOptions()) shouldBe
      Refuse(reason, s"test: cannot build `key_1` on db.movies — $reason; the unique index is kept.")
  }

  it should "refuse an index that differs in more than uniqueness, before looking at uniqueness, saying so in full" in {
    val existing = index("key_1", "sparse" -> BsonBoolean.TRUE)
    val reason   = s"the existing index ${existing.toJson} differs in more than uniqueness"
    settled(existing, new IndexOptions().unique(true)) shouldBe Refuse(
      reason, s"test: cannot build `key_1` on db.movies in place — $reason; the old index is kept. Rebuild it by hand.")
  }

  it should "read a stored sparse: false as no sparseness, and a unique flag it does not have as false" in {
    settled(index("key_1", "sparse" -> BsonBoolean.FALSE), new IndexOptions()) shouldBe Keep
    settled(index("key_1", "unique" -> BsonBoolean.FALSE), new IndexOptions()) shouldBe Keep
    settled(index("key_1", "sparse" -> BsonBoolean.TRUE), new IndexOptions().sparse(true)) shouldBe Keep
  }

  it should "compare an expiry whatever width it was stored in" in {
    settled(index("key_1", "expireAfterSeconds" -> new BsonInt32(60)), new IndexOptions().expireAfter(60L, java.util.concurrent.TimeUnit.SECONDS)) shouldBe Keep
    settled(index("key_1", "expireAfterSeconds" -> new BsonInt64(60)), new IndexOptions().expireAfter(61L, java.util.concurrent.TimeUnit.SECONDS)) shouldBe a[Refuse]
  }

  "onSameKeys" should "prefer the index of the wanted name, else the first on the keys" in {
    val first  = index("a_1")
    val second = index("b_1")
    val other  = new BsonDocument("key", new BsonDocument("else", new BsonInt32(1))).append("name", new BsonString("else_1"))
    val keys   = new BsonDocument("key", new BsonInt64(1))
    onSameKeys(Seq(other, first, second), keys, "b_1") shouldBe Some(second)
    onSameKeys(Seq(other, first, second), keys, "zzz") shouldBe Some(first)
    onSameKeys(Seq(other), keys, "a_1") shouldBe None
  }

  "defaultName" should "spell Mongo's own name" in {
    defaultName(new BsonDocument("a", new BsonInt32(1)).append("b", new BsonInt32(-1))) shouldBe "a_1_b_-1"
  }

  it should "spell a text, a fractional and a non-numeric direction as they are" in {
    defaultName(new BsonDocument("title", new BsonString("text"))) shouldBe "title_text"
    defaultName(new BsonDocument("score", new org.bson.BsonDouble(1.5))) shouldBe "score_1.5"
    defaultName(new BsonDocument("nested", new BsonDocument("x", new BsonInt32(1)))) shouldBe "nested_{\"x\": 1}"
  }
}
