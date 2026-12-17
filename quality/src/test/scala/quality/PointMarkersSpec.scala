package quality

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.ThePoint.thePoint

/** Where a test's point marker may stand, and that a test case without one is accepted (quality.PointMarkers), each shape and its twin; and
 *  the families measure reading a test member's marked assertions as no logic (quality.Families). */
class PointMarkersSpec extends AnyFlatSpec with Matchers {

  private def tree(text: String) = MethodMeasures.parse("ASpec.scala", text).fold(fail(_), identity)
  private def reading(body: String): PointMarkers.Reading = PointMarkers.of(tree(s"class ASpec {\n$body\n}"))

  "a marker closing its test case" should "be well placed, the test marked" in {
    val read = reading("""  "a" should "b" in {
                         |    val x = 1
                         |    thePoint { x shouldBe 1 }
                         |  }
                         |  it should "c" in eventually { thePoint { 2 shouldBe 2 } }
                         |  test("d") { thePoint(assert(true)) }""".stripMargin)
    thePoint { read shouldBe PointMarkers.Reading(Nil) }
  }

  "a test case without a marker" should "be accepted: the marker is optional" in {
    val read = reading("""  "a" should "b" in { 1 shouldBe 1 }
                         |  it should "c" in { thePoint { 2 shouldBe 2 } }""".stripMargin)
    thePoint { read shouldBe PointMarkers.Reading(Nil) }
  }

  "a marker not last, a second marker, a marker outside every test" should "each be misplaced" in {
    val read = reading("""  "a" should "b" in {
                         |    thePoint { 1 shouldBe 1 }
                         |    val after = 2
                         |  }
                         |  it should "c" in {
                         |    thePoint { 1 shouldBe 1 }
                         |    thePoint { 2 shouldBe 2 }
                         |  }
                         |  def helper(): Unit = thePoint { 3 shouldBe 3 }""".stripMargin)
    thePoint {
      read.misplaced shouldBe Seq(3 -> PointMarkers.Rule.LastStatement, 7 -> PointMarkers.Rule.LastStatement,
        8 -> PointMarkers.Rule.OnePerTest, 10 -> PointMarkers.Rule.LastStatement)
    }
  }

  "the assertion lines" should "be the assertions inside a marker, not its setup statements" in {
    val lines = PointMarkers.assertionLines(tree("""class ASpec {
                                                   |  "a" should "b" in {
                                                   |    thePoint {
                                                   |      val y = compute()
                                                   |      y shouldBe 1
                                                   |      assert(y > 0)
                                                   |    }
                                                   |  }
                                                   |}""".stripMargin))
    thePoint { lines shouldBe Set(5, 6) }
  }

  "a test member's marked assertions" should "be no logic to the families measure, unmarked ones still are" in {
    val text = """package a
                 |class Member extends Root {
                 |  "x" should "y" in {
                 |    thePoint { compute() shouldBe 1 }
                 |  }
                 |  "z" should "w" in {
                 |    compute() shouldBe 2
                 |  }
                 |}""".stripMargin
    val member = Families.typesOf(Families.Source("a/src/test/scala/a/Member.scala", text, production = false), tree(text))
      .find(_.name == "Member").getOrElse(fail("no Member"))
    // lines 3 and 6 register their tests (`should`, `in`: infix operators, logic to the measure as before)
    thePoint { member.logicLines shouldBe Seq(3, 6, 7) }
  }

  "the rows" should "hold the limit at 0, one row a source with a misplaced marker" in {
    val found = Seq("a.scala" -> PointMarkers.Reading(Seq(3 -> PointMarkers.Rule.OnePerTest)), "b.scala" -> PointMarkers.Reading(Nil))
    thePoint { PointMarkers.rows(found) shouldBe Seq("limit\tpoint-marker\t0", "point-marker\ta.scala\t1") }
  }
}
