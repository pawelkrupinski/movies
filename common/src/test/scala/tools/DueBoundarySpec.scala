package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The boundary arithmetic of a phase-spread schedule: boundaries at `phase + n·period`, a refresh counted toward one, due once the next is reached. */
class DueBoundarySpec extends AnyFlatSpec with Matchers {
  import DueBoundary.*

  private val period = 100L
  private val phase  = 30L // boundaries: ..., -70, 30, 130, 230, ...

  "a key refreshed after a boundary under the preceding count" should "be due exactly when the next boundary is reached" in {
    // refreshed at 150 → counted toward the boundary 130; due again at 230
    isDue(150, 229, phase, period, PrecedingBoundary) shouldBe false
    isDue(150, 230, phase, period, PrecedingBoundary) shouldBe true
    isDue(150, 231, phase, period, PrecedingBoundary) shouldBe true
    nextDueMillis(150, phase, period, PrecedingBoundary) shouldBe 230
    // refreshed exactly on a boundary counts toward it; before the first boundary it counts toward the one before
    isDue(130, 229, phase, period, PrecedingBoundary) shouldBe false
    nextDueMillis(130, phase, period, PrecedingBoundary) shouldBe 230
    nextDueMillis(0, phase, period, PrecedingBoundary) shouldBe 30
  }

  "a key refreshed late in its window under the nearest count" should "count toward the boundary after it, and be due one more after that" in {
    // refreshed at 190 → nearest boundary 230 (distance 40 < 60); due when 330 is reached
    isDue(190, 329, phase, period, NearestBoundary) shouldBe false
    isDue(190, 330, phase, period, NearestBoundary) shouldBe true
    nextDueMillis(190, phase, period, NearestBoundary) shouldBe 330
    // refreshed early in the window → nearest is the boundary before it, due at the next
    nextDueMillis(150, phase, period, NearestBoundary) shouldBe 230
    // halfway between two boundaries rounds up, to the later one
    nextDueMillis(180, phase, period, NearestBoundary) shouldBe 330
    nextDueMillis(179, phase, period, NearestBoundary) shouldBe 230
  }

  "the longest gap" should "be a period under the preceding count and a period and a half under the nearest" in {
    PrecedingBoundary.longestGapPeriods shouldBe 1.0
    NearestBoundary.longestGapPeriods shouldBe 1.5
  }

  "the hashed phase" should "be stable per key and fall inside the period" in {
    val keys = Seq("scrape|A", "scrape|B", "rating|C", "")
    keys.foreach { key =>
      val phaseOf = hashedPhaseMillis(key, period)
      phaseOf should (be >= 0L and be < period)
      hashedPhaseMillis(key, period) shouldBe phaseOf
    }
    keys.map(hashedPhaseMillis(_, 86400000L)).distinct.size should be > 1
  }
}
