package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class HeapPressureShareSpec extends AnyFlatSpec with Matchers {

  "HeapPressure.shareOf" should "be the held share of the ceiling" in {
    HeapPressure.shareOf(held = 50, max = 100) shouldBe 0.5
  }

  it should "be zero when the JVM states no ceiling" in {
    HeapPressure.shareOf(held = 50, max = 0) shouldBe 0.0
    HeapPressure.shareOf(held = 50, max = Long.MaxValue) shouldBe 0.0
  }
}
