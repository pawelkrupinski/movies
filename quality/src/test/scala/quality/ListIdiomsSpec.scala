package quality

import java.nio.file.Files

import scala.meta.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The list idioms (the owner, 2026-12-13; CLAUDE.md, "Lists: Nil, and prepend"): each shape that counts, and its twin that
 *  does not. */
class ListIdiomsSpec extends AnyFlatSpec with Matchers {

  private def tree(body: String): Source = MethodMeasures.parse("Example.scala", s"object Example {\n$body\n}").fold(fail(_), identity)
  private def empties(body: String): Seq[String] = ListIdioms.empties(tree(body)).map(_.what)
  private def appends(body: String): Seq[String] = ListIdioms.appends(tree(body)).map(_.what)

  "List.empty and an empty List()" should "count" in {
    empties("val a = List.empty[Int]\nval b: List[Int] = List.empty\nval c = scala.List.empty\nval d = List()\nval e = List[Int]()") shouldBe
      Seq("List.empty", "List.empty", "List.empty", "List()", "List()")
  }

  they should "not count as Nil, another collection's empty, or a List with elements" in {
    empties("val a: List[Int] = Nil\nval b = Vector.empty[Int]\nval c = Seq.empty\nval d = List(1)\nval e = Map.empty") shouldBe empty
  }

  "an append to a certain List" should "count: a literal, Nil, toList, a cons, an ascription, a List-typed name, a fold's List accumulator" in {
    appends("val a = List(1) :+ 2") shouldBe Seq("List :+")
    appends("val a = Nil :+ 2") shouldBe Seq("List :+")
    appends("def f(xs: Seq[Int]) = xs.toList :+ 2") shouldBe Seq("List :+")
    appends("def f(xs: List[Int]) = (1 :: xs) :+ 2") shouldBe Seq("List :+")
    appends("def f(xs: List[Int]) = xs :+ 2") shouldBe Seq("List :+")
    appends("def f(xs: List[Int]) = xs.appended(2)") shouldBe Seq("List .appended")
    appends("var seen: List[Int] = Nil\ndef f(x: Int) = seen :+= x") shouldBe Seq("List :+=")
    appends("val seen = List(1)\nval more = seen ++ List(2)") shouldBe Seq("List ++ List(...)")
    appends("def f(xs: Seq[Int]) = xs.foldLeft(List.empty[Int])((acc, x) => acc :+ x)") shouldBe Seq("List :+")
    appends("def f(xs: Seq[Int]) = xs.foldRight(Nil: List[Int]) { (x, acc) => acc :+ x }") shouldBe Seq("List :+")
  }

  it should "not count: a Vector, Seq or Array append, a prepend, a concatenation of two Lists, an untyped name" in {
    appends("def f(xs: Vector[Int]) = xs :+ 2") shouldBe empty
    appends("val a = Vector(1) :+ 2\nval b = Seq(1) :+ 2\nval c = Array(1) :+ 2") shouldBe empty
    appends("def f(xs: List[Int]) = (2 :: xs).reverse") shouldBe empty
    appends("def f(xs: List[Int], ys: List[Int]) = xs ++ ys") shouldBe empty
    appends("def f(xs: Seq[Int]) = xs.foldLeft(Vector.empty[Int])((acc, x) => acc :+ x)") shouldBe empty
    appends("def f(rows: Seq[Int]) = { val xs = rows.map(_ + 1); xs :+ 2 }") shouldBe empty // inferred only: the limit
  }

  "the rows" should "hold both kinds at 0, one row a source and kind with an instance" in {
    val found = Seq(("a.scala", Seq(Safety.Finding(3, "List.empty")), Nil), ("b.scala", Nil, Nil))
    ListIdioms.rows(found) shouldBe Seq("limit\tlist-empty\t0", "limit\tlist-append\t0", "list-empty\ta.scala\t1")
    ListIdioms.explained(found) shouldBe Seq("list-empty\ta.scala\tfinding\ta.scala:3\tList.empty")
  }

  "the sources" should "be every Scala tree, tests and project/ included, the measures' fixtures aside" in {
    val root = Files.createTempDirectory("list-idioms")
    def write(path: String): Unit = { val p = root.resolve(path); Files.createDirectories(p.getParent); Files.writeString(p, "object A") }
    Seq("web/src/main/scala/A.scala", "worker/src/it/scala/B.scala", "repochecks/src/fixtures/scala/C.scala", "project/D.scala",
      "project/target/E.scala", "common/src/test/scala/tools/measurefixture/F.scala", "web/src/main/twirl/G.scala").foreach(write)
    ListIdioms.sources(root).map(_.path) shouldBe
      Seq("project/D.scala", "repochecks/src/fixtures/scala/C.scala", "web/src/main/scala/A.scala", "worker/src/it/scala/B.scala")
  }

  "a build source in sbt's Scala 2" should "be read too" in {
    ListIdioms.measure(Seq(QualityReport.SourceFile("project/X.scala", "object X { val a = List.empty[Int]; def f(implicit x: Int) = x }"))) shouldBe
      Seq(("project/X.scala", Seq(Safety.Finding(1, "List.empty")), Nil))
  }
}
