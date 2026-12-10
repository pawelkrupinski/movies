package services.readmodel

import tools.ScanOutcome
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What one catch-up pass tallies, pure: rows seen, rows re-projected, a throw, and whether the floor may rise. */
class CatchUpTallySpec extends AnyFlatSpec with Matchers {
  "A tally" should "count a row only when it was re-projected, and mark a throw" in {
    val tally = CatchUpTally.empty.reprojected.reprojected
    tally.caughtUp shouldBe 2
    tally.failures shouldBe 0
    tally.threw.failures shouldBe 1
  }

  it should "remember the rows it saw" in {
    val tally = CatchUpTally.empty.seen("a")
    tally.unseen("a") shouldBe false
    tally.unseen("b") shouldBe true
  }

  it should "let the floor rise only on complete scans with no failed projection" in {
    CatchUpTally.empty.scanned(ScanOutcome.complete).caughtUpAll shouldBe true
    CatchUpTally.empty.scanned(ScanOutcome.Incomplete(new RuntimeException("short"))).caughtUpAll shouldBe false
    CatchUpTally.empty.caughtUpAll shouldBe false
    CatchUpTally.empty.scanned(ScanOutcome.complete).threw.caughtUpAll shouldBe false
  }

  "A row of the overlap" should "count only when it wrote something and no delivered event waits for its apply" in {
    CatchUpTally.countsOverlap(written = 1, backlog = CatchUpTally.Backlog.Applied) shouldBe true
    CatchUpTally.countsOverlap(written = 0, backlog = CatchUpTally.Backlog.Applied) shouldBe false
    CatchUpTally.countsOverlap(written = 1, backlog = CatchUpTally.Backlog.Queued) shouldBe false
  }
}
