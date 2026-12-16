package quality

import java.nio.file.{Files, Path}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The test code's clone measure (2026-12-09): the test trees and the kits are read, production and fixtures are not, and
 *  a clone group is a `test-copies` row of the files it spans, one file included. */
class TestClonesSpec extends AnyFlatSpec with Matchers {

  private def block(name: String): String =
    s"  def $name(xs: Seq[Int]): Int = {\n" + (1 to 10).map(i => s"    val v$i = xs.map(x => x * $i + 1).filter(_ > $i).sum\n").mkString + "    0\n  }\n"

  private def write(root: Path, path: String, text: String): Unit = {
    val file = root.resolve(path)
    Files.createDirectories(file.getParent)
    Files.writeString(file, text)
  }

  "the test sources" should "be every module's test, it and page Scala and the kits', never production or fixtures" in {
    val root = Files.createTempDirectory("test-clones")
    Seq("web/src/test/scala/ASpec.scala", "worker/src/it/scala/BSpec.scala", "web/src/page/scala/CSpec.scala", "testkit/src/main/scala/D.scala",
      "itkit/src/main/scala/E.scala", "web/src/main/scala/Prod.scala", "scrapers/src/fixtures/scala/F.scala").foreach(write(root, _, "object X\n"))
    TestClones.testSources(root).map(_.path) shouldBe Seq("itkit/src/main/scala/E.scala", "testkit/src/main/scala/D.scala",
      "web/src/page/scala/CSpec.scala", "web/src/test/scala/ASpec.scala", "worker/src/it/scala/BSpec.scala")
  }

  "a block copied inside one test file and across two" should "be rows of their file sets, held to the limits" in {
    val one = "package a\n\nobject One {\n" + block("f") + block("g") + "}\n"
    val two = "package a\n\nobject Two {\n" + block("h") + "}\n"
    val groups = Clones.of(Seq("a/src/test/scala/OneSpec.scala" -> one, "a/src/test/scala/TwoSpec.scala" -> two))
    TestClones.cloneRows(groups) should contain allOf ("limit\ttest-copies\t0", "limit\ttest-clone-tokens\t50",
      "test-copies\ta/src/test/scala/OneSpec.scala|a/src/test/scala/TwoSpec.scala\t3")
    TestClones.report(groups).mkString("\n") should include("1 clone groups, 3 copies")
  }

  "a test method past 50 lines" should "be a test-method-lines row, and one of 50 lines none" in {
    def method(name: String, lines: Int): String = s"  def $name(): Unit = {\n" + "    println(1)\n" * (lines - 2) + "  }\n"
    val text = "package a\n\nclass LongSpec {\n" + method("long", 51) + method("fits", 50) + "}\n"
    val path = "a/src/test/scala/LongSpec.scala"
    val long = TestClones.longMethods(Seq(path -> MethodMeasures.parse(path, text), "a/src/test/scala/Bad.scala" -> Left("unreadable")))
    long shouldBe Seq(s"$path:LongSpec.long" -> 51)
    TestClones.lengthRows(long) shouldBe Seq("limit\ttest-method-lines\t50", s"test-method-lines\t$path:LongSpec.long\t51")
  }
}
