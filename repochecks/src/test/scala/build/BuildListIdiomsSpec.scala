package build

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The list rule holds the build's own `project/` sources too (CLAUDE.md, "Lists: Nil, and prepend": "every Scala source --
 *  production, tests, it, page, the kits, `project/`"), which the shared library's measures do not read ([[BuildListIdioms]]). */
class BuildListIdiomsSpec extends AnyFlatSpec with Matchers {

  private def found(text: String): (Seq[BuildListIdioms.Finding], Seq[BuildListIdioms.Finding]) = {
    val tree = BuildListIdioms.parse("Snippet.scala", text).fold(error => fail(error), identity)
    (BuildListIdioms.empties(tree), BuildListIdioms.appends(tree))
  }

  "the build's list measure" should "see each empty List and each append to a List its text proves, in Scala 2 syntax" in {
    val (empties, appends) = found(
      """object Build {
        |  def rows(xs: List[String]): List[String] = xs :+ "last"
        |  val seed = List.empty[Int]
        |  val none = List()
        |  def grown = (1 to 3).foldLeft(List[Int]()) { (acc, n) => acc ++ List(n) }
        |  val literal = List(1) :+ 2
        |  def procedure() { println(seed) }
        |}""".stripMargin)
    empties.map(_.shape) shouldBe Seq("List.empty", "List()", "List()")
    appends.map(f => f.line -> f.shape) shouldBe Seq(2 -> "List :+", 5 -> "List ++ List(...)", 6 -> "List :+")
  }

  it should "leave a Nil, a prepend and an append to a Vector or a Seq alone" in {
    found(
      """object Build {
        |  def walk(seen: Vector[String], more: Seq[String]): Seq[String] = (seen :+ "x") ++ (more :+ "y")
        |  val start: List[Int] = Nil
        |  def grown = (1 to 3).foldLeft[List[Int]](Nil)((acc, n) => n :: acc).reverse
        |}""".stripMargin) shouldBe (Nil, Nil)
  }

  "the build's project/ sources" should "hold no empty List but Nil and no append to a List" in {
    val sources = deploy.RepoFile.listed("project")(file => file.isFile && file.getName.endsWith(".scala"))
    val findings = sources.flatMap { source =>
      val path = s"project/${source.getName}"
      val tree = BuildListIdioms.parse(path, deploy.RepoFile.read(path)).fold(error => fail(error), identity)
      (BuildListIdioms.empties(tree) ++ BuildListIdioms.appends(tree)).map(f => s"$path:${f.line}: ${f.shape}")
    }
    thePoint {
      findings shouldBe empty
    }
  }
}
