package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.FailureRun.Attempt.*

class FailureRunSpec extends AnyFlatSpec with Matchers {

  private def fail(previous: Option[FailureRun], at: Long) = Some(FailureRun.failed(previous, at))

  "FailureRun" should "retry a first failure" in {
    FailureRun.failed(None, 1000L) shouldBe FailureRun(1, 1000L, Retrying)
  }

  it should "not give up on many failures inside the span" in {
    val run = (1 to 20).foldLeft(Option.empty[FailureRun])((p, i) => fail(p, 1000L + i))
    run.map(_.attempt) shouldBe Some(Retrying)
  }

  it should "not give up on a long span of too few failures" in {
    val run = fail(fail(None, 0L), FailureRun.GiveUpAfterMillis * 10)
    run.map(_.attempt) shouldBe Some(Retrying)
  }

  it should "give up once, on the failure that makes the run long and many, and then keep failing quietly" in {
    val early = (1 until FailureRun.GiveUpAfterFailures).foldLeft(Option.empty[FailureRun])((p, i) => fail(p, (i - 1).toLong))
    val gaveUp = fail(early, FailureRun.GiveUpAfterMillis)
    gaveUp.map(_.attempt) shouldBe Some(GaveUp)
    fail(gaveUp, FailureRun.GiveUpAfterMillis + 1).map(_.attempt) shouldBe Some(StillFailing)
  }

  it should "start a new run after a success dropped the old one" in {
    FailureRun.failed(None, 99L) shouldBe FailureRun(1, 99L, Retrying)
  }

  it should "give up past the thresholds too, not only exactly on them" in {
    val burst  = (1 to 6).foldLeft(Option.empty[FailureRun])((p, i) => fail(p, i.toLong))   // six failures, a few ms: still retrying
    burst.map(_.attempt) shouldBe Some(Retrying)
    val later  = fail(burst, FailureRun.GiveUpAfterMillis + 10_000L)                         // the seventh, well over a minute in
    later shouldBe Some(FailureRun(7, 1L, GaveUp))
  }

  it should "not give up just short of the span, however many failures" in {
    val run = (1 to 9).foldLeft(Option.empty[FailureRun])((p, i) => fail(p, if i == 9 then FailureRun.GiveUpAfterMillis - 1 else 0L))
    run.map(_.attempt) shouldBe Some(Retrying)
  }
}
