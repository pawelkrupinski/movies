package services

import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The seed of `SeededProperties`: fixed by default, moved only by a number in `PROPERTY_SEED`, and a seed makes the draws. */
class SeededPropertiesSpec extends AnyFlatSpec with Matchers {

  private def drawsAt(seed: Option[String]): List[Int] = {
    val base = SeededProperties.baseSeed(seed)
    (0 until 10).map(i => Gen.choose(0, 1000000).pureApply(Gen.Parameters.default, org.scalacheck.rng.Seed(base + i))).toList
  }

  "the base seed" should "be the fixed one when PROPERTY_SEED is unset or no number" in {
    SeededProperties.baseSeed(None) shouldBe SeededProperties.DefaultSeed
    SeededProperties.baseSeed(Some("abc")) shouldBe SeededProperties.DefaultSeed
    SeededProperties.baseSeed(Some("")) shouldBe SeededProperties.DefaultSeed
  }

  it should "be the number PROPERTY_SEED names" in {
    SeededProperties.baseSeed(Some("42")) shouldBe 42L
    SeededProperties.baseSeed(Some(" -7 ")) shouldBe -7L
  }

  "two runs of one seed" should "draw the same values, and another seed other ones" in {
    drawsAt(Some("42")) shouldBe drawsAt(Some("42"))
    drawsAt(None) shouldBe drawsAt(None)
    drawsAt(Some("42")) should not be drawsAt(Some("43"))
    drawsAt(Some("42")) should not be drawsAt(None)
  }
}
