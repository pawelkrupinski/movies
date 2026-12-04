package services.lookupfill

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*

/** A round's pace is waited out BETWEEN its asks, as a turn of its pace, never while holding what the budget's readers
 *  (the metrics, the round's counters) wait on. */
class LookupFillBudgetPaceSpec extends AnyFlatSpec with Matchers {
  "acquire" should "wait its turn without holding the budget: a reader is answered meanwhile" in {
    val pacing  = new java.util.concurrent.CountDownLatch(1)
    val release = new java.util.concurrent.CountDownLatch(1)
    val turns   = new tools.Turns {
      def await(): Unit = { pacing.countDown(); release.await() }
      def close(): Unit = ()
    }
    val budget  = new LookupFillBudget(5, turns)
    budget.acquire("tmdb", "u1") shouldBe true            // the first ask waits for nothing
    // A raw thread: the case races or blocks this thread against the test's own, and needs its handle (join, state, interrupt).
    val asking  = Thread.ofPlatform().unstarted(() => { budget.acquire("tmdb", "u2"); () })
    asking.start(); pacing.await()
    // Answered while the ask still waits its turn. Not read off the reader's Thread.State: a reader BLOCKED or WAITING
    // for a moment on the JVM's own locks (class loading, thread start and exit) read as the budget held (Main #3277).
    val reading = java.util.concurrent.CompletableFuture.supplyAsync(() => budget.remaining)
    val seen    = scala.util.Try(reading.get(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS))
    release.countDown(); asking.join()
    seen shouldBe scala.util.Success(3)
  }

  it should "still take one turn before every ask but the first, and stop at the allowance" in {
    val taken  = scala.collection.mutable.Buffer.empty[Long]
    val budget = new LookupFillBudget(3, services.identity.adapters.LookupFillSpec.recordedTurns(taken)(2.seconds))
    (1 to 4).map(n => budget.acquire("tmdb", s"u$n")) shouldBe Seq(true, true, true, false)
    taken.toSeq shouldBe Seq(2000L, 2000L)
    budget.deferred.get shouldBe 1
  }
}
