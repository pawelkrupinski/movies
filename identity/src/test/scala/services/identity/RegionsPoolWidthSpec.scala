package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** [[Regions.poolWidth]] and [[Regions.inOrder]]: when a pool is made, and that its results and failures come back as the items'. */
class RegionsPoolWidthSpec extends AnyFlatSpec with Matchers {
  "One thread or fewer than two items" should "make no pool; otherwise a pool no wider than the items" in {
    thePoint {
      Seq(Regions.poolWidth(5, 1), Regions.poolWidth(5, 0), Regions.poolWidth(1, 3), Regions.poolWidth(0, 3)).distinct shouldBe Seq(None)
      Regions.poolWidth(count = 2, threads = 8) shouldBe Some(2)
      Regions.poolWidth(count = 9, threads = 4) shouldBe Some(4)
    }
  }

  "Items run on a pool" should "come back in order, and a failure comes back as its own exception" in {
    Regions.inOrder(Seq(3, 1, 2), 3)(_ * 10) shouldBe Seq(30, 10, 20)
    val boom = new IllegalStateException("boom")
    thePoint {
      intercept[IllegalStateException](Regions.inOrder(Seq(1, 2), 2)(n => if (n == 2) throw boom else n)) shouldBe boom
    }
  }
}
