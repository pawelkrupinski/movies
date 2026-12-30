package services.tasks

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A ring wakes ONE parked worker: the oldest still waiting. A waiter that gave up (its backstop ran out) between the ring's
 *  poll and its claim is passed over, so the ring is not lost on it: [[TaskDoorbell.ring]] goes on to the next. */
class TaskDoorbellSpec extends AnyFlatSpec with Matchers {
  private def doorbell = new TaskDoorbell(tools.SpecStopwatch.Frozen)

  "A ring" should "wake the oldest waiter still parked, passing over one that gave up" in {
    val gaveUp = new TaskDoorbell.Waiter
    val parked = new TaskDoorbell.Waiter
    val bell   = doorbell
    gaveUp.giveUp() shouldBe true
    bell.waiters.add(gaveUp); bell.waiters.add(parked)
    bell.ring()
    parked.awaited(0L) shouldBe true
    bell.waiters.isEmpty shouldBe true
  }

  it should "wake nobody, and say nothing, when no one is parked" in {
    val bell = doorbell
    bell.ring()
    bell.generation shouldBe 1L
  }
}
