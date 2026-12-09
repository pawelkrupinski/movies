package quality

import scala.meta.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The string ids, one shape each that counts and its twin that does not (CLAUDE.md, "Typed ids, not strings", the owner,
 *  2026-12-09). */
class TypedIdsSpec extends AnyFlatSpec with Matchers {

  private def tree(source: String): Source = MethodMeasures.parse("Example.scala", source).fold(fail(_), identity)
  private def found(source: String): Seq[String] = TypedIds.of(tree(source)).map(_.what)

  "a parameter naming an id" should "count when declared a bare String, Int or Long" in {
    found("object O { def f(filmId: String, tmdbId: Int, runId: Long): Unit = () }") shouldBe
      Seq("filmId: String", "tmdbId: Int", "runId: Long")
  }

  it should "count a collection or a repetition of one" in {
    found("object O { def f(filmIds: Seq[String], cinemaIds: Set[String], imdbId: Option[String], ids: String*): Unit = () }") shouldBe
      Seq("filmIds: Seq[String]", "cinemaIds: Set[String]", "imdbId: Option[String]")
    found("object O { def f(venueIds: String*): Unit = () }") shouldBe Seq("venueIds: String*")
  }

  it should "not count when typed" in {
    found("object O { def f(filmId: FilmId, filmIds: Seq[FilmId], byFilmId: Map[String, Int]): Unit = () }") shouldBe empty
  }

  it should "count a constructor's, an abstract def's and a lambda's, but not an override def's" in {
    found("final case class Row(filmId: String, title: String)") shouldBe Seq("filmId: String")
    found("trait Repo { def find(filmId: String): Option[Int] }") shouldBe Seq("filmId: String")
    found("object O { val f = (filmId: String) => filmId.length }") shouldBe Seq("filmId: String")
    found("class Mongo extends Repo { override def find(filmId: String): Option[Int] = None }") shouldBe empty
  }

  "a field naming an id" should "count when declared a bare type, not when inferred or overriding" in {
    found("trait T { def x: Int; val filmId: String; var runId: Long }") shouldBe Seq("filmId: String", "runId: Long")
    found("object O { val filmId: String = \"f1\"; val tmdbId = 3 }") shouldBe Seq("filmId: String")
    found("class C extends T { override val filmId: String = \"f1\" }") shouldBe empty
    found("final case class Row(override val filmId: String)") shouldBe empty
  }

  "a name" should "be an id when it ends in Id or Ids after a lower-case letter or digit, or is a city's or venue's slug" in {
    Seq("filmId", "tmdbIds", "chain2Id", "citySlug", "venueSlugs").filterNot(TypedIds.isIdName) shouldBe empty
    Seq("id", "ids", "uuid", "paid", "valid", "Id", "slug", "filmIdText").filter(TypedIds.isIdName) shouldBe empty
  }

  "the rows" should "count a source's string ids against limit 0, and explain each" in {
    val measurement = QualityReport.measureAll(Seq(
      QualityReport.SourceFile("m/src/main/scala/A.scala", "object A { def f(filmId: String, cinemaId: String) = 0 }"),
      QualityReport.SourceFile("m/src/main/scala/B.scala", "object B { def f(filmId: FilmId) = 0 }")))
    TypedIds.rows(measurement.stringIds) shouldBe Seq("limit\tstring-id\t0", "string-id\tm/src/main/scala/A.scala\t2")
    TypedIds.explained(measurement.stringIds) shouldBe Seq(
      "string-id\tm/src/main/scala/A.scala\tfinding\tm/src/main/scala/A.scala:1\tfilmId: String",
      "string-id\tm/src/main/scala/A.scala\tfinding\tm/src/main/scala/A.scala:1\tcinemaId: String")
  }
}
