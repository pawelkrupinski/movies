package services.lookupfill

import _root_.tools.DedicatedThreads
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
    val asking  = DedicatedThreads.unstarted(() => { budget.acquire("tmdb", "u2"); () })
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

  // A deferral that escaped a round was logged as "round failed: not answered: deferred: <url>", the TMDB v3 key in
  // the url's query with it (worker-de, 2026-12-13): the gap names its url as every log line does, key masked.
  "a deferred ask" should "name its url with the credential masked" in {
    val unasked = new tools.HttpFetch {
      def get(url: String): String = fail(s"a deferred ask reached the wire: $url")
      def post(url: String, body: String, contentType: String): String = fail(s"a deferred ask reached the wire: $url")
    }
    val live = new LookupFillLiveFetch(unasked, new LookupFillBudget(0, tools.Turns.Unpaced(Duration.Zero)))
    val gap  = intercept[LookupGap](live.get("https://api.themoviedb.org/3/movie/64509?language=en-US&api_key=s3cr3t"))
    gap.getMessage shouldBe "not answered: deferred: https://api.themoviedb.org/3/movie/64509?language=en-US&api_key=***"
  }
}
