package services.identity.vocabulary

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PopularityBucketSpec extends AnyFlatSpec with Matchers {
  "A popularity's bucket" should "be its floored log2, clamped below at 1e-3" in {
    Seq(0.0, 1.0, 1.9, 2.0, 8.0, 100.0).map(PopularityBucket.of) shouldBe Seq(-10, 0, 0, 1, 3, 6)
  }

  "A bucket's representative" should "sit mid-way in log space inside the bucket" in {
    Seq(-2, 0, 3, 6).map(PopularityBucket.representative) shouldBe Seq(0.375, 1.5, 12.0, 96.0)
  }

  "A stored popularity" should "be its bucket's representative" in {
    Seq(0.0, 13.0, 100.0).map(PopularityBucket.rounded) shouldBe Seq(PopularityBucket.representative(-10), 12.0, 96.0)
  }
}
