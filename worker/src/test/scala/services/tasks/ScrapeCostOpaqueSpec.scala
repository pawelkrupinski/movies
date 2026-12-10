package services.tasks

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `ScrapeCost` is an opaque Int (CLAUDE.md, "Typed ids, not strings"): its raw value at run time, never a boxed value class. */
class ScrapeCostOpaqueSpec extends AnyFlatSpec with Matchers {
  "a scrape cost" should "be its raw task count at run time" in {
    ScrapeCost(8).toString shouldBe "8"
    val doubled: Int => Int = _ * 2
    val ofCost: ScrapeCost => Int = cost => doubled(cost.tasks)
    ofCost(ScrapeCost(8)) shouldBe 16
  }
}
