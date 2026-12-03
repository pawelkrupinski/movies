package services.readmodel

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What one catch-up pass tallies, pure: rows seen, rows re-projected, a throw, and whether the floor may rise. */
class CatchUpTallySpec extends AnyFlatSpec with Matchers {
  "A tally" should "count a row only when it was re-projected, and mark a throw" in {
    val tally = CatchUpTally.empty.projected(Some(true)).projected(Some(false)).projected(Some(true))
    tally.caughtUp shouldBe 2
    tally.failed shouldBe false
    tally.projected(None).failed shouldBe true
  }

  it should "remember the rows it saw" in {
    val tally = CatchUpTally.empty.seen("a")
    tally.unseen("a") shouldBe false
    tally.unseen("b") shouldBe true
  }

  it should "let the floor rise only on complete scans with no failed projection" in {
    CatchUpTally.empty.scanned(complete = true).caughtUpAll shouldBe true
    CatchUpTally.empty.scanned(complete = false).caughtUpAll shouldBe false
    CatchUpTally.empty.scanned(complete = true).projected(None).caughtUpAll shouldBe false
  }

  "A row of the overlap" should "count only when it wrote something and no delivered event waits for its apply" in {
    CatchUpTally.countsOverlap(written = 1, backlogApplied = true) shouldBe true
    CatchUpTally.countsOverlap(written = 0, backlogApplied = true) shouldBe false
    CatchUpTally.countsOverlap(written = 1, backlogApplied = false) shouldBe false
  }
}
