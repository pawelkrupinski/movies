package services.tmdb

import org.bson.{BsonDocument, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** A layer that keeps its writes to itself ([[ShadowedWritesTmdbDocuments]]): what the replay and the capture share. */
class ShadowedWritesTmdbDocumentsSpec extends AnyFlatSpec with Matchers {

  private def doc(fields: (String, String)*): BsonDocument = {
    val d = new BsonDocument()
    fields.foreach { case (k, v) => d.put(k, new BsonString(v)) }
    d
  }

  /** `below`'s documents as they are, every write kept in the layer. */
  private def over(below: TmdbDocuments): ShadowedWritesTmdbDocuments = new ShadowedWritesTmdbDocuments {
    protected def unwritten(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument]        = below.get(kind, ids)
    protected def unwrittenAnswers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = below.answers(kind, ids)
  }

  "A layer shadowing writes" should "keep a write to itself, read back as written, never reaching the store below" in {
    val below = new InMemoryTmdbDocuments
    below.put(TmdbKind.Marker, Seq("a" -> doc("v" -> "below")))
    val layer = over(below)
    layer.put(TmdbKind.Marker, Seq("a" -> doc("v" -> "layer"), "b" -> doc("v" -> "new")))
    thePoint {
      layer.get(TmdbKind.Marker, Seq("a", "b", "a")) shouldBe Map("a" -> doc("v" -> "layer"), "b" -> doc("v" -> "new"))
      below.get(TmdbKind.Marker, Seq("a", "b")) shouldBe Map("a" -> doc("v" -> "below"))
    }
  }

  it should "read an id it was never written from the subclass, whole or as an answer" in {
    val below = new InMemoryTmdbDocuments
    below.put(TmdbKind.Film, Seq("1" -> doc("record" -> "r", "extra" -> "x")))
    val layer = over(below)
    thePoint {
      layer.get(TmdbKind.Film, Seq("1")) shouldBe Map("1" -> doc("record" -> "r", "extra" -> "x"))
      layer.answers(TmdbKind.Film, Seq("1")) shouldBe Map("1" -> doc("record" -> "r"))
    }
  }

  it should "project a document written here as an answer, as every store does" in {
    val layer = over(new InMemoryTmdbDocuments)
    layer.put(TmdbKind.Film, Seq("1" -> doc("record" -> "r", "extra" -> "x")))
    thePoint {
      layer.answers(TmdbKind.Film, Seq("1")) shouldBe Map("1" -> doc("record" -> "r"))
    }
  }

  it should "hand out copies: an edit of a document read, or of one written, reaches neither side" in {
    val layer   = over(new InMemoryTmdbDocuments)
    val written = doc("v" -> "kept")
    layer.put(TmdbKind.Marker, Seq("a" -> written))
    written.put("v", new BsonString("edited after the write"))
    layer.get(TmdbKind.Marker, Seq("a"))("a").put("v", new BsonString("edited after the read"))
    thePoint {
      layer.get(TmdbKind.Marker, Seq("a")) shouldBe Map("a" -> doc("v" -> "kept"))
    }
  }
}
