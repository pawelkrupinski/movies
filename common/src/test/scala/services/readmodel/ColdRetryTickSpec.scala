package services.readmodel

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.ColdRetryTick.{Backoff, Step}

class ColdRetryTickSpec extends AnyFlatSpec with Matchers {

  "the reopen backoff" should "double 1, 3, 7 ... ticks and stop at the cap" in {
    val waits = Iterator.iterate(Backoff.Fresh)(_.reopened(maxTicks = 20)).drop(1).take(6).map(_.ticksUntilReopen).toList
    waits shouldBe List(1, 3, 7, 15, 20, 20)
  }

  "a dead stream with the backoff spent" should "be reopened, the backoff untouched" in {
    val decision = ColdRetryTick.decide(streamsLive = false, Backoff(2, 0), hydrated = true, catchUpOwed = false)
    decision.step shouldBe Step.Reopen
    decision.backoff shouldBe Backoff(2, 0)
  }

  "a dead stream still backing off" should "wait a tick, reading only a model that never hydrated" in {
    ColdRetryTick.decide(streamsLive = false, Backoff(1, 3), hydrated = true, catchUpOwed = false) shouldBe
      ColdRetryTick.Decision(Step.Hold(coldReload = false), Backoff(1, 2))
    ColdRetryTick.decide(streamsLive = false, Backoff(1, 1), hydrated = false, catchUpOwed = false) shouldBe
      ColdRetryTick.Decision(Step.Hold(coldReload = true), Backoff(1, 0))
  }

  "live streams" should "reset the backoff and read a cold model, then an owed catch-up, then nothing" in {
    val spent = Backoff(4, 7)
    ColdRetryTick.decide(streamsLive = true, spent, hydrated = false, catchUpOwed = true) shouldBe ColdRetryTick.Decision(Step.ColdRead, Backoff.Fresh)
    ColdRetryTick.decide(streamsLive = true, spent, hydrated = true, catchUpOwed = true) shouldBe ColdRetryTick.Decision(Step.CatchUp, Backoff.Fresh)
    ColdRetryTick.decide(streamsLive = true, spent, hydrated = true, catchUpOwed = false) shouldBe ColdRetryTick.Decision(Step.Idle, Backoff.Fresh)
  }

  "the checkpoint-failure log" should "count the held-back ticks only when there are some" in {
    ColdRetryTick.heldSuffix(0) shouldBe ""
    ColdRetryTick.heldSuffix(3) shouldBe " (3 more failed since the last line)"
  }

  "a checkpoint read" should "be unavailable when it failed, else the position (none from a standalone)" in {
    val failure = tools.ReadOutcome.fromFailure(new RuntimeException("mongo down"))
    ColdRetryTick.checkpointOf(failure) shouldBe a[ColdRetryTick.Checkpoint.Unavailable]
    ColdRetryTick.checkpointOf(tools.ReadOutcome.none("standalone")) shouldBe ColdRetryTick.Checkpoint.Taken(None)
  }
}
