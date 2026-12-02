package tools

import java.time.Instant

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*

/** A scheduler's tick hands out each turn: a waiter waits for the tick, never for time it sleeps through. */
class TurnsSpec extends AnyFlatSpec with Matchers {

  private def parkedOnTurn(thread: Thread): Unit =
    while (thread.isAlive && thread.getState != Thread.State.WAITING) Thread.onSpinWait()

  "Scheduled turns" should "hand a waiting caller its turn on the pace's tick, and none before" in {
    val scheduler = new ManualScheduler(new MutableClock(Instant.EPOCH))
    val turns     = Turns.scheduled(scheduler)(10.seconds)
    val passed    = new java.util.concurrent.CountDownLatch(1)
    val waiter    = new Thread(() => { turns.await(); passed.countDown() })
    waiter.start(); parkedOnTurn(waiter)
    scheduler.advance(java.time.Duration.ofMillis(9999))
    passed.getCount shouldBe 1                        // a millisecond short of the pace: still waiting
    scheduler.advance(java.time.Duration.ofMillis(1))
    waiter.join()                                     // the tick handed it its turn
    passed.getCount shouldBe 0
  }

  it should "hold at most one turn for a caller not yet waiting, so a run that fell behind is not let through in a burst" in {
    val scheduler = new ManualScheduler(new MutableClock(Instant.EPOCH))
    val turns     = Turns.scheduled(scheduler)(1.second)
    scheduler.advance(java.time.Duration.ofSeconds(5))   // five ticks, nobody waiting
    turns.await()                                         // the one turn held
    val second = new Thread(() => turns.await())
    second.start(); parkedOnTurn(second)
    second.getState shouldBe Thread.State.WAITING         // the other four were never banked
    scheduler.advance(java.time.Duration.ofSeconds(1))
    second.join()
  }

  it should "stop ticking once closed" in {
    val scheduler = new ManualScheduler(new MutableClock(Instant.EPOCH))
    val turns     = Turns.scheduled(scheduler)(1.second)
    scheduler.pendingDueMillis should have size 1
    turns.close()
    scheduler.pendingDueMillis shouldBe empty
  }

  it should "never wait at a pace of nothing, nor schedule anything for it" in {
    val scheduler = new ManualScheduler(new MutableClock(Instant.EPOCH))
    Turns.scheduled(scheduler)(Duration.Zero).await()
    scheduler.pendingDueMillis shouldBe empty
  }
}
