package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** [[Versioned.putIf]]: the in-memory stores' compare-and-set over their keyed rows. */
class VersionedSpec extends AnyFlatSpec with Matchers {

  "Versioned.putIf" should "land a row never written when 0 is expected, at version 1" in {
    Versioned.putIf(Map.empty[String, Versioned[String]], "a", 0L)("x") shouldBe
      (Map("a" -> Versioned("x", 1L)), VersionedWrite.Landed)
  }

  it should "land over the version it expects, one version on" in {
    Versioned.putIf(Map("a" -> Versioned("x", 3L)), "a", 3L)("y") shouldBe
      (Map("a" -> Versioned("y", 4L)), VersionedWrite.Landed)
  }

  it should "leave the rows as they are, unbuilt, when the row has moved on" in {
    val rows  = Map("a" -> Versioned("x", 3L))
    var built = false
    Versioned.putIf(rows, "a", 2L) { built = true; "y" } shouldBe (rows, VersionedWrite.Moved)
    built shouldBe false
  }

  "VersionedWrite.of" should "say Landed when the guard matched and Moved when it did not" in {
    VersionedWrite.of(matched = true) shouldBe VersionedWrite.Landed
    VersionedWrite.of(matched = false) shouldBe VersionedWrite.Moved
  }
}
