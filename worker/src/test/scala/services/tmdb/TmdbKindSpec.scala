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
}
