package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ScanOutcomeSpec extends AnyFlatSpec with Matchers {

  "ScanOutcome.rowsOrThrow" should "give the rows of a complete scan and throw the context over the cause of a short one" in {
    ScanOutcome.rowsOrThrow(ScanOutcome.Complete)(Seq(1), "scan") shouldBe Seq(1)
    val cause  = new RuntimeException("short")
    val thrown = the[IllegalStateException] thrownBy ScanOutcome.rowsOrThrow(ScanOutcome.Incomplete(cause))(Seq(1), "scan")
    thrown.getMessage shouldBe "scan"
    thrown.getCause shouldBe cause
  }

  "ScanOutcome.delivered" should "hand an answer over as one page and be complete" in {
    var pages = Seq.empty[Seq[Int]]
    ScanOutcome.delivered(ReadOutcome.Answered(Seq(1, 2)))(rows => pages = pages :+ rows) shouldBe ScanOutcome.Complete
    pages shouldBe Seq(Seq(1, 2))
  }

  it should "deliver nothing and be incomplete for a failed read, naming its cause" in {
    val cause   = new RuntimeException("down")
    var pages   = 0
    val outcome = ScanOutcome.delivered(ReadOutcome.Failed(ReadFailure.Thrown(cause)))(_ => pages += 1)
    outcome shouldBe ScanOutcome.Incomplete(cause)
    pages shouldBe 0
  }

  it should "deliver nothing and be incomplete for an absence" in {
    var pages = 0
    val outcome = ScanOutcome.delivered(ReadOutcome.none("corpus"))(_ => pages += 1)
    outcome.isComplete shouldBe false
    outcome.explain should include("the corpus read was absent")
    pages shouldBe 0
  }

  "ScanOutcome.explain" should "say complete, or name the cause's class and message" in {
    ScanOutcome.Complete.explain shouldBe "complete"
    ScanOutcome.Incomplete(new IllegalStateException("short")).explain shouldBe "incomplete: IllegalStateException: short"
  }

  "ScanOutcome.collected" should "wrap the rows of a complete scan, and carry a short one's cause as the failure" in {
    ScanOutcome.Complete.collected(Seq(1)) shouldBe ReadOutcome.Answered(Seq(1))
    val cause = new RuntimeException("short")
    ScanOutcome.Incomplete(cause).collected(Seq(1)) shouldBe ReadOutcome.Failed(ReadFailure.Thrown(cause))
  }

  "ScanOutcome.of" should "be complete when whole, else incomplete with the reason as its exception's message" in {
    ScanOutcome.of(whole = true, "why") shouldBe ScanOutcome.Complete
    val outcome = ScanOutcome.of(whole = false, "the cache was short")
    outcome.isComplete shouldBe false
    outcome.explain should endWith("the cache was short")
  }
}
