package services.identity.vocabulary

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The one-sided 95% Wilson bounds of a rate, which the calibration certifies its thresholds at. */
class RateBoundsSpec extends AnyFlatSpec with Matchers {
  "the Wilson bounds of a rate" should "be the vacuous ones for no count, and bracket the rate otherwise" in {
    (RateBounds.upper95(0, 0), RateBounds.lower95(0, 0)) shouldBe (1.0, 0.0)
    val (lower, upper) = (RateBounds.lower95(8, 10), RateBounds.upper95(8, 10))
    lower should (be > 0.5 and be < 0.8)
    upper should (be > 0.8 and be < 1.0)
    // a published value: 80/100 at one-sided 95% is 0.8575 above, 0.7267 below
    RateBounds.upper95(80, 100) shouldBe 0.8575 +- 0.0005
    RateBounds.lower95(80, 100) shouldBe 0.7267 +- 0.0005
  }

  it should "never pass 1 above nor 0 below, and tighten as the count grows" in {
    RateBounds.upper95(10, 10) shouldBe 1.0
    RateBounds.lower95(0, 10) shouldBe 0.0 +- 1e-12
    (RateBounds.upper95(8, 10) - RateBounds.lower95(8, 10)) should be > (RateBounds.upper95(800, 1000) - RateBounds.lower95(800, 1000))
    RateBounds.upperBound(8, 10, RateBounds.OneSided95) shouldBe RateBounds.upper95(8, 10)
    RateBounds.lowerBound(8, 10, RateBounds.OneSided95) shouldBe RateBounds.lower95(8, 10)
  }
}
