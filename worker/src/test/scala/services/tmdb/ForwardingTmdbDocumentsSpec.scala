package services.tmdb

import org.bson.{BsonDocument, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

/** The read hooks of [[ForwardingTmdbDocuments]]: a layer that watches or filters reads writes one hook, no member. */
class ForwardingTmdbDocumentsSpec extends AnyFlatSpec with Matchers {

  private def doc(field: String, value: String): BsonDocument = new BsonDocument(field, new BsonString(value))

  /** The store below with a held film and family answer, and a layer noting each read and withholding family "b". */
  private def layer() = {
    val below = new InMemoryTmdbDocuments
    below.put(TmdbKind.Film, Seq("1" -> doc("record", "r")))
    below.put(TmdbKind.Family, Seq("a" -> doc("v", "a"), "b" -> doc("v", "b")))
    val seen = mutable.ArrayBuffer.empty[String]
    val docs = new ForwardingTmdbDocuments(below) {
      override protected def aroundGet(kind: TmdbKind, ids: Seq[String])(read: => Map[String, BsonDocument]) = {
        seen += s"get ${kind.collection} ${ids.mkString(",")}"; read - "b"
      }
      override protected def aroundAnswers(kind: TmdbKind, ids: Seq[String])(read: => Map[String, BsonDocument]) = {
        seen += s"answers ${kind.collection} ${ids.mkString(",")}"; read - "b"
      }
    }
    (docs, seen)
  }

  "A forwarding layer's read hooks" should "see every whole-document and answer read, and shape what each returns" in {
    val (docs, seen) = layer()
    docs.get(TmdbKind.Family, Seq("a", "b")).keySet shouldBe Set("a")
    docs.answers(TmdbKind.Family, Seq("a", "b")).keySet shouldBe Set("a")
    docs.answersReadThrough(TmdbKind.Family, Seq("b")) shouldBe empty
    seen.toSeq shouldBe Seq(s"get ${TmdbKind.Family.collection} a,b", s"answers ${TmdbKind.Family.collection} a,b",
      s"answers ${TmdbKind.Family.collection} b")
  }

  it should "forward a film's hit whole, past the answer hook, and every write as asked" in {
    val (docs, seen) = layer()
    docs.filmHits(Seq("1"))
    docs.put(TmdbKind.Family, Seq("c" -> doc("v", "c")))
    docs.get(TmdbKind.Family, Seq("c")).keySet shouldBe Set("c")
    seen.toSeq shouldBe Seq(s"get ${TmdbKind.Family.collection} c")
  }
}
