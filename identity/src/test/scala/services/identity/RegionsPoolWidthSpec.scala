package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** [[Regions.poolWidth]] and [[Regions.inOrder]]: when a pool is made, and that its results and failures come back as the items'. */
class RegionsPoolWidthSpec extends AnyFlatSpec with Matchers {
  "One thread or fewer than two items" should "make no pool; otherwise a pool no wider than the items" in {
    Seq(Regions.poolWidth(5, 1), Regions.poolWidth(5, 0), Regions.poolWidth(1, 3), Regions.poolWidth(0, 3)).distinct shouldBe Seq(None)
    Regions.poolWidth(count = 2, threads = 8) shouldBe Some(2)
    Regions.poolWidth(count = 9, threads = 4) shouldBe Some(4)
  }

  "Items run on a pool" should "come back in order, and a failure comes back as its own exception" in {
    Regions.inOrder(Seq(3, 1, 2), 3)(_ * 10) shouldBe Seq(30, 10, 20)
    val boom = new IllegalStateException("boom")
    thePoint {
      intercept[IllegalStateException](Regions.inOrder(Seq(1, 2), 2)(n => if n == 2 then throw boom else n)) shouldBe boom
    }
  }

  "Units of listings packed into batches" should "merge the ones that overlap, smallest batch first, and open another where a batch would pass the limit" in {
    import models.ListingKey
    def key(title: String): ListingKey = ListingKey.Published("helios", title, None, Nil)
    val (a, b, c, d, e) = (key("a"), key("b"), key("c"), key("d"), key("e"))
    // a-b, b-c and c-d chain into one unit of four; e stands alone, and is the smaller
    val chained: Seq[Set[ListingKey]] = Seq(Set(a, b), Set(b, c), Set(c, d), Set(e))
    Regions.pack(chained, limit = 4) shouldBe Seq(Set(e), Set(a, b, c, d))
    Regions.pack(chained, limit = 5) shouldBe Seq(Set(a, b, c, d, e))
    // the same units in another order pack alike
    Regions.pack(chained.reverse, limit = 4) shouldBe Regions.pack(chained, limit = 4)
    Regions.pack(Nil, limit = 4) shouldBe empty
  }

  "The root of a chained set" should "be found, and every set on the path left pointing straight at it" in {
    val parent = Array(1, 2, 3, 3, 4)
    Regions.rootOf(parent, 0) shouldBe 3
    thePoint {
      parent.toSeq shouldBe Seq(3, 3, 3, 3, 4)
    }
  }
}
