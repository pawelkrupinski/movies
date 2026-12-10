package tools

import org.bson.{BsonString, Document}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A field of another type is absent; a bug in the read is not swallowed with it (CLAUDE.md, "Errors are seen, calls are total"). */
class BsonFieldSpec extends AnyFlatSpec with Matchers {

  private val document = new Document("flag", true).append("name", "x").append("tags", java.util.List.of("a", "b"))

  "a stored field" should "be read when it has the asked type" in {
    BsonField.of(document.getBoolean("flag", false)) shouldBe Some(true)
    BsonField.of(document.getList("tags", classOf[String])).map(_.size) shouldBe Some(2)
  }

  it should "read as absent when it is missing, null or of another type" in {
    BsonField.of(document.getString("missing")) shouldBe None
    BsonField.of(document.getBoolean("name", false)) shouldBe None
    BsonField.of(document.getList("flag", classOf[String])) shouldBe None
    BsonField.of(new BsonString("x").asNumber()) shouldBe None
  }

  "anything else the read throws" should "propagate: a bug, not a field that is not there" in {
    an[IllegalStateException] should be thrownBy BsonField.of[Boolean](throw new IllegalStateException("a bug"))
    a[NullPointerException] should be thrownBy BsonField.of(document.getString("missing").length)
  }
}
