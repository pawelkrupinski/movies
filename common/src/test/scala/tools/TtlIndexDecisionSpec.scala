package tools

import scala.util.{Failure, Success}

import org.bson.{BsonDocument, BsonInt32, BsonInt64, BsonString}
import org.mongodb.scala.Document
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TtlIndexDecisionSpec extends AnyFlatSpec with Matchers {
  import TtlIndexDecision.*

  "decide" should "say an index with the wanted expiry agrees" in {
    decide(Success(Some("ttl" -> 60L)), 60L) shouldBe Agrees
  }

  it should "name the index and its expiry when they differ" in {
    decide(Success(Some("ttl" -> 30L)), 60L) shouldBe Disagrees("ttl", 30L)
  }

  it should "say there is none when there is no TTL index" in {
    decide(Success(None), 60L) shouldBe Absent
  }

  it should "leave an unreadable answer as it is, never as an absent index" in {
    val failure = new RuntimeException("no read")
    decide(Failure(failure), 60L) shouldBe Unreadable(failure)
  }

  "readBackMismatch" should "accept the wanted expiry and describe any other reading" in {
    readBackMismatch(Success(Some(60L)), 60L) shouldBe None
    readBackMismatch(Success(Some(30L)), 60L) shouldBe Some("30")
    readBackMismatch(Success(None), 60L) shouldBe Some("ABSENT")
    readBackMismatch(Failure(new RuntimeException("down")), 60L) shouldBe Some("UNREADABLE (down)")
  }

  "ttlIndexOn" should "find the single-field index on the field with an expiry, whatever the number's width" in {
    def spec(key: String, name: String, expire: Option[org.bson.BsonValue]) = {
      val doc = new BsonDocument("key", new BsonDocument(key, new BsonInt32(1))).append("name", new BsonString(name))
      expire.foreach(doc.append("expireAfterSeconds", _))
      Document(doc)
    }
    val indexes = Seq(spec("_id", "_id_", None), spec("at", "plain", None), spec("other", "o", Some(new BsonInt32(5))),
      spec("at", "at_1", Some(new BsonInt64(120))))
    ttlIndexOn(indexes, "at") shouldBe Some("at_1" -> 120L)
    ttlIndexOn(indexes, "missing") shouldBe None
  }

  it should "skip a compound index holding the field" in {
    val compound = Document(new BsonDocument("key", new BsonDocument("at", new BsonInt32(1)).append("b", new BsonInt32(1)))
      .append("name", new BsonString("c")).append("expireAfterSeconds", new BsonInt32(5)))
    ttlIndexOn(Seq(compound), "at") shouldBe None
  }
}
