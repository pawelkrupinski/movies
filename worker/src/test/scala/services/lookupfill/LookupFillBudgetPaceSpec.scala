package services.lookupfill

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*

/** A round's pace is waited out BETWEEN its asks, never while holding what the budget's readers (the metrics, the
 *  round's counters) wait on. */
class LookupFillBudgetPaceSpec extends AnyFlatSpec with Matchers {
  "acquire" should "wait its pace without holding the budget: a reader is answered meanwhile" in {
    val pacing  = new java.util.concurrent.CountDownLatch(1)
    val release = new java.util.concurrent.CountDownLatch(1)
    val budget  = new LookupFillBudget(5, 1.second, _ => { pacing.countDown(); release.await() })
    budget.acquire("tmdb", "u1") shouldBe true            // the first ask waits for nothing
    val asking  = new Thread(() => { budget.acquire("tmdb", "u2"); () })
    asking.start(); pacing.await()
    var seen    = -1
    val reader  = new Thread(() => seen = budget.remaining)
    reader.start()
    while (reader.isAlive && reader.getState != Thread.State.WAITING && reader.getState != Thread.State.BLOCKED) Thread.onSpinWait()
    val answered = !reader.isAlive
    release.countDown(); asking.join(); reader.join()
    answered shouldBe true
    seen shouldBe 3
  }

  it should "still wait one pace before every ask but the first, and stop at the allowance" in {
    val slept  = scala.collection.mutable.Buffer.empty[Long]
    val budget = new LookupFillBudget(3, 2.seconds, slept += _)
    (1 to 4).map(n => budget.acquire("tmdb", s"u$n")) shouldBe Seq(true, true, true, false)
    slept.toSeq shouldBe Seq(2000L, 2000L)
    budget.deferred.get shouldBe 1
  }
}
