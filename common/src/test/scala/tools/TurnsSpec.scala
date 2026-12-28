package tools

import java.time.Instant

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*

/** A scheduler's tick hands out each turn: a waiter waits for the tick, never for time it sleeps through. */
class TurnsSpec extends AnyFlatSpec with Matchers {

  /** `body` started on a thread of its own: that thread, and a latch it counts down once `body` returned. */
  private def started(body: => Unit): (Thread, java.util.concurrent.CountDownLatch) = {
    val thread = new java.util.concurrent.CompletableFuture[Thread]
    val done   = new java.util.concurrent.CountDownLatch(1)
    DedicatedThreads.execute { () => thread.complete(Thread.currentThread()); body; done.countDown() }
    (thread.get(SpecTimeouts.Settle.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS), done)
  }

  /** Until `thread` waits (on its turn) or has ended. */
  private def parkedOnTurn(thread: Thread): Unit =
    while thread.isAlive && thread.getState != Thread.State.WAITING do Thread.onSpinWait()

  private def returned(done: java.util.concurrent.CountDownLatch): Boolean =
    done.await(SpecTimeouts.Settle.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)

  "Scheduled turns" should "hand a waiting caller its turn on the pace's tick, and none before" in {
    val scheduler = new ManualScheduler(new MutableClock(Instant.EPOCH))
    val turns     = Turns.scheduled(scheduler)(10.seconds)
    val (waiter, passed) = started(turns.await())
    parkedOnTurn(waiter)
    scheduler.advance(java.time.Duration.ofMillis(9999))
    passed.getCount shouldBe 1                        // a millisecond short of the pace: still waiting
    scheduler.advance(java.time.Duration.ofMillis(1))
    returned(passed) shouldBe true                    // the tick handed it its turn
  }

  it should "hold at most one turn for a caller not yet waiting, so a run that fell behind is not let through in a burst" in {
    val scheduler = new ManualScheduler(new MutableClock(Instant.EPOCH))
    val turns     = Turns.scheduled(scheduler)(1.second)
    scheduler.advance(java.time.Duration.ofSeconds(5))   // five ticks, nobody waiting
    turns.await()                                         // the one turn held
    val (second, passed) = started(turns.await())
    parkedOnTurn(second)
    passed.getCount shouldBe 1                            // the other four were never banked
    scheduler.advance(java.time.Duration.ofSeconds(1))
    returned(passed) shouldBe true
  }

  it should "stop ticking once closed" in {
    val scheduler = new ManualScheduler(new MutableClock(Instant.EPOCH))
    val turns     = Turns.scheduled(scheduler)(1.second)
    scheduler.pendingDueMillis should have size 1
    turns.close()
    scheduler.pendingDueMillis shouldBe empty
    scheduler.interruptingCancels shouldBe 0              // a stopped tick lets a running one finish
  }

  it should "never wait at a pace of nothing, nor schedule anything for it" in {
    val scheduler = new ManualScheduler(new MutableClock(Instant.EPOCH))
    Turns.scheduled(scheduler)(Duration.Zero).await()
    scheduler.pendingDueMillis shouldBe empty
  }

  it should "never wait at a negative pace either, nor schedule anything for it" in {
    val scheduler = new ManualScheduler(new MutableClock(Instant.EPOCH))
    Turns.scheduled(scheduler)(Duration(-1, SECONDS)).await()
    scheduler.pendingDueMillis shouldBe empty
  }

  "unpaced turns" should "never wait, whatever the pace asked for, and close quietly" in {
    val turns = Turns.Unpaced(10.seconds)
    turns.await()
    turns.close()
  }
}
