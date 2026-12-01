package services.readmodel

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import ReadModelDerivationPass.{Armed, Pass, Slice, SliceWalk}

/** The derivation pass's transitions, decided from what the marker holds and what a slice returned. */
class DerivationPassStepsSpec extends AnyFlatSpec with Matchers {
  private val v1      = DerivationVersion("v1")
  private val v2      = DerivationVersion("v2")
  private val history = Seq(Derivation(v1, DerivationScope.Full), Derivation(v2, DerivationScope.Cards))
  private val walk    = new SliceWalk { def rows = 3; def reproject(slice: Int, scope: DerivationScope) = (0, true) }

  "A store current under this code" should "owe nothing, and void progress towards another version" in {
    ReadModelDerivationPass.armed(walk, Some(v2), None, history) shouldBe Armed.Current(None)
    ReadModelDerivationPass.armed(walk, Some(v2), Some(DerivationProgress(v2, 0)), history) shouldBe Armed.Current(None)
    ReadModelDerivationPass.armed(walk, Some(v2), Some(DerivationProgress(v1, 9)), history) shouldBe Armed.Current(Some(DerivationProgress(v2, 0)))
  }

  "A store behind this code" should "owe the pass of the changes since, from slice 0" in {
    ReadModelDerivationPass.armed(walk, Some(v1), None, history) shouldBe Armed.Owed(Pass.Running(walk, DerivationScope.Cards, 0, 0, true), 0)
    ReadModelDerivationPass.armed(walk, None, None, history) shouldBe Armed.Owed(Pass.Running(walk, DerivationScope.Full, 0, 0, true), 0)
  }

  it should "resume at the slice an earlier pass towards this version reached, and only that" in {
    ReadModelDerivationPass.armed(walk, Some(v1), Some(DerivationProgress(v2, 7)), history) shouldBe
      Armed.Owed(Pass.Running(walk, DerivationScope.Cards, 7, 0, true), 7)
    ReadModelDerivationPass.armed(walk, Some(v1), Some(DerivationProgress(v1, 7)), history) shouldBe
      Armed.Owed(Pass.Running(walk, DerivationScope.Cards, 0, 0, true), 0)
  }

  "A slice" should "move the pass on and record the progress while every slice so far was complete" in {
    val running = Pass.Running(walk, DerivationScope.Full, 4, 10, complete = true)
    ReadModelDerivationPass.afterSlice(running, 5, complete = true, v2) shouldBe
      Slice.Continue(running.copy(nextSlice = 5, written = 15), Some(DerivationProgress(v2, 5)))
  }

  it should "record no progress once a slice missed a row" in {
    val running = Pass.Running(walk, DerivationScope.Full, 4, 10, complete = true)
    ReadModelDerivationPass.afterSlice(running, 5, complete = false, v2) shouldBe
      Slice.Continue(running.copy(nextSlice = 5, written = 15, complete = false), None)
  }

  it should "finish the pass past the last content slice" in {
    val last = Pass.Running(walk, DerivationScope.Full, SweptProjection.ContentSlices - 1, 0, complete = true)
    ReadModelDerivationPass.afterSlice(last, 1, complete = true, v2) shouldBe
      Slice.Finished(last.copy(nextSlice = SweptProjection.ContentSlices, written = 1))
  }
}
