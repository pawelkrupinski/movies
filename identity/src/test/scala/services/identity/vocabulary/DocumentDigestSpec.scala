package services.identity.vocabulary

import org.mongodb.scala.bson.{BsonDocument, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** Which digested documents a store's write skips: those whose digest the store holds already. */
class DocumentDigestSpec extends AnyFlatSpec with Matchers {
  private def digested(text: String) = DocumentDigest.of(new BsonDocument("text", new BsonString(text)), "digest")
  private def digestOf(doc: BsonDocument) = doc.getInt64("digest").getValue

  "A digested write" should "skip a document stored with its digest, and write one stored otherwise, without one or not at all" in {
    val same = digested("same"); val edited = digested("edited"); val bare = digested("bare"); val fresh = digested("fresh")
    val docs   = Seq("same" -> same, "edited" -> edited, "bare" -> bare, "fresh" -> fresh)
    val stored = Map("same" -> Some(digestOf(same)), "edited" -> Some(digestOf(same)), "bare" -> None)
    thePoint {
      DocumentDigest.moved(docs, stored, "digest").map(_._1) shouldBe Seq("edited", "bare", "fresh")
    }
  }
}
