package services.tasks

import java.time.Instant

import scala.util.{Failure, Success}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.tasks.HandlerOutcome.{Deferred, Done, Reschedule, Skipped}
import models.TaskType
import services.tasks.TaskSettlement.Settled
import services.tasks.WorkerTaskMetrics.Outcome
import tools.ThePoint.thePoint

/** What a task comes to from its handler's answer: a value, decided with no queue, observer or clock. */
class TaskSettlementDecideSpec extends AnyFlatSpec with Matchers {

  private val now         = Instant.parse("2026-11-30T12:00:00Z")
  private val maxAttempts = TaskWorker.MaxAttempts(3)
  private def task(attempts: Int) = Task("t1", TaskType.ScrapeChunk, "key", Map.empty, attempts)
  private def decide(outcome: scala.util.Try[HandlerOutcome], attempts: Int = 1, pool: PoolState = PoolState.Running) =
    TaskSettlement.decide(task(attempts), outcome, pool, maxAttempts, now)

  "A task no handler is wired for" should "go back to waiting, held off, its attempt given back" in {
    thePoint {
      TaskSettlement.decided(task(1), None, pool = PoolState.Running, maxAttempts, now) shouldBe
        Settled.Release(Some("no handler for ScrapeChunk"), Some(now.plusMillis(TaskWorker.NoHandlerBackoff.toMillis)), refundAttempt = AttemptRefund.Refund, Outcome.NoHandler)
    }
  }

  it should "be settled as its handler's outcome when one is wired" in {
    thePoint {
      TaskSettlement.decided(task(1), Some(Success(Done)), pool = PoolState.Running, maxAttempts, now) shouldBe decide(Success(Done))
    }
  }

  "A success" should "complete the task and fire the chain hook, even while stopping" in {
    thePoint {
      decide(Success(Done)) shouldBe Settled.Complete(Outcome.Done, chained = true)
      decide(Success(Skipped), pool = PoolState.Stopping) shouldBe Settled.Complete(Outcome.Skipped, chained = true)
    }
  }

  "Anything else while stopping" should "hand the task back at once, its attempt given back" in {
    thePoint {
      decide(Failure(new RuntimeException("interrupted")), pool = PoolState.Stopping) shouldBe TaskSettlement.HandedBack
      decide(Success(Reschedule(Some("x"))), pool = PoolState.Stopping) shouldBe TaskSettlement.HandedBack
    }
  }

  "A reschedule" should "release the task on its backoff, charging the attempt" in {
    thePoint {
      decide(Success(Reschedule(Some("503")))) shouldBe
        Settled.Release(Some("503"), Some(now.plusMillis(TaskWorker.retryBackoffFor(1).toMillis)), refundAttempt = AttemptRefund.Keep, Outcome.Rescheduled)
    }
  }

  it should "exhaust the task past its attempts" in {
    thePoint {
      decide(Success(Reschedule(Some("503"))), attempts = 3) shouldBe
        Settled.Complete(Outcome.Exhausted, chained = false, errors =
          Seq("Task ScrapeChunk/key exhausted 3 attempts — dropping it (last error: 503)."))
    }
  }

  "A deferral" should "hold the task to its own instant, capped at the longest backoff, refunding the attempt" in {
    val soon = now.plusSeconds(60)
    thePoint {
      decide(Success(Deferred(Some("circuit open"), Some(soon)))) shouldBe
        Settled.Release(Some("circuit open"), Some(soon), refundAttempt = AttemptRefund.Refund, Outcome.Deferred)
      decide(Success(Deferred(None, Some(now.plusSeconds(86400))))) shouldBe
        Settled.Release(None, Some(now.plusMillis(TaskWorker.MaxBackoff.toMillis)), refundAttempt = AttemptRefund.Refund, Outcome.Deferred)
      decide(Success(Deferred(None, None)), attempts = 3) shouldBe
        Settled.Release(None, Some(now.plusMillis(TaskWorker.retryBackoffFor(3).toMillis)), refundAttempt = AttemptRefund.Refund, Outcome.Deferred)
    }
  }

  "A host that turned the task back unsent" should "defer it to when the host takes requests again, refunding the attempt" in {
    // A paused host (its 429 gate past the caller's horizon) or an open breaker: the task never reached the wire, so it
    // comes back when the host does -- even on its last attempt, never exhausted by a pause.
    val paused = new tools.CircuitOpenException("api.themoviedb.org", 30000L, Some("the 429 gate for this host"))
    decide(Failure(paused), attempts = 3) shouldBe
      Settled.Release(Some(paused.getMessage), Some(now.plusSeconds(30)), refundAttempt = AttemptRefund.Refund, Outcome.Deferred)
    val behindEveryRoute = new tools.AllBackendsFailedException("all down", List("proxy", "direct"),
      List(new java.io.IOException("proxy refused"), paused))
    thePoint {
      decide(Failure(behindEveryRoute)) shouldBe
        Settled.Release(Some(paused.getMessage), Some(now.plusSeconds(30)), refundAttempt = AttemptRefund.Refund, Outcome.Deferred)
      decide(Failure(new tools.CircuitOpenException("h", 86400000L))).asInstanceOf[Settled.Release].notBefore shouldBe
        Some(now.plusMillis(TaskWorker.MaxBackoff.toMillis))
    }
  }

  "A deterministic failure" should "complete the task as permanent, without the chain hook" in {
    thePoint {
      decide(Failure(new IllegalArgumentException("bad payload"))) shouldBe
        Settled.Complete(Outcome.Permanent, chained = false, errors =
          Seq("Task ScrapeChunk/key failed permanently on attempt 1 — dropping it without retry, a retry would replay it: bad payload"))
    }
  }

  "A transient failure" should "retry on the backoff, and past its attempts log both the failure and the exhaustion" in {
    val failure = new RuntimeException("timeout")
    decide(Failure(failure)) shouldBe
      Settled.Release(Some(tools.FailureText.of(failure)), Some(now.plusMillis(TaskWorker.retryBackoffFor(1).toMillis)),
        refundAttempt = AttemptRefund.Keep, Outcome.Failed, Seq("Task ScrapeChunk/key failed: timeout"))
    val exhausted = decide(Failure(failure), attempts = 3)
    thePoint {
      exhausted.warnings shouldBe Seq("Task ScrapeChunk/key failed: timeout")
      // a give-up is an ERROR line, the retried attempt before it a WARN
      exhausted.errors shouldBe Seq(
        s"Task ScrapeChunk/key exhausted 3 attempts — dropping it (last error: ${tools.FailureText.of(failure)}).")
    }
  }
}
