package quality

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The `construction-io` rows (ConstructionIo) over `sbt effectSites`' construction sites: a row a type, its sites its
 *  distinct source lines, keyed by its source name. */
class ConstructionIoSpec extends AnyFlatSpec with Matchers {

  private val lines = Seq(
    "w/A.scala\ta.b.Boot$\t4\ta.b.Boot$#<clinit>\tjava.lang.System#getenv",
    "w/A.scala\ta.b.Boot$\t6\ta.b.Boot$#<clinit>\ta.b.Boot$#load -> java.nio.file.Files#readAllBytes",
    "w/A.scala\ta.b.Boot$\t6\ta.b.Boot$#$init$$$anonfun$1\tjava.nio.file.Files#size",
    "w/C.scala\ta.Outer$Inner\t9\ta.Outer$Inner#<init>\tjava.time.Clock#instant",
    "", "not\ta\trow")

  "a type's source name" should "drop its package, keep `$` for an object and dot a nested type" in {
    Seq("a.b.Foo", "a.b.Foo$", "a.Outer$Inner", "a.Outer$Inner$", "Top").map(ConstructionIo.sourceName) shouldBe
      Seq("Foo", "Foo$", "Outer.Inner", "Outer.Inner$", "Top")
  }

  "the rows" should "count each type's distinct source lines, under the limit 0" in {
    ConstructionIo.rows(ConstructionIo.sites(lines)) shouldBe
      Seq("limit\tconstruction-io\t0", "construction-io\tw/A.scala:Boot$\t2", "construction-io\tw/C.scala:Outer.Inner\t1")
  }

  "the explanation" should "list every site with the body's method and its path to IO" in {
    ConstructionIo.explained(ConstructionIo.sites(lines)).head shouldBe
      "construction-io\tw/A.scala:Boot$\tsite\tw/A.scala:4\ta.b.Boot$#<clinit>\tjava.lang.System#getenv"
    ConstructionIo.explained(ConstructionIo.sites(lines)) should have size 4
  }
}
