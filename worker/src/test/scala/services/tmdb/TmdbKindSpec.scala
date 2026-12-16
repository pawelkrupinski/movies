package services.tmdb

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** [[TmdbKind.perKind]]: the per-kind table of a store's own state. */
class TmdbKindSpec extends AnyFlatSpec with Matchers {
  "perKind" should "hold one fresh value for every kind, none shared between kinds" in {
    val table = TmdbKind.perKind(new java.util.concurrent.ConcurrentHashMap[String, String]())
    table.keySet shouldBe TmdbKind.values.toSet
    table(TmdbKind.Film).put("a", "b")
    table(TmdbKind.Person).containsKey("a") shouldBe false
    table.values.map(System.identityHashCode).toSet should have size TmdbKind.values.length.toLong
  }

  "fileInto" should "file each document as the caller holds it, a later one replacing an earlier, into its kind's map alone" in {
    val table = TmdbKind.perKind(new java.util.concurrent.ConcurrentHashMap[String, String]())
    val doc   = (v: String) => new org.bson.BsonDocument("v", new org.bson.BsonString(v))
    TmdbKind.fileInto(table, TmdbKind.Film, Seq("1" -> doc("old"), "2" -> doc("two")))(_.getString("v").getValue)
    TmdbKind.fileInto(table, TmdbKind.Film, Seq("1" -> doc("new")))(_.getString("v").getValue)
    table(TmdbKind.Film).get("1") shouldBe "new"
    table(TmdbKind.Film).get("2") shouldBe "two"
    table(TmdbKind.Person).isEmpty shouldBe true
  }
}
