package services.tasks

import java.time.Instant

import scala.util.{Failure, Success}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.tasks.HandlerOutcome.{Deferred, Done, Reschedule, Skipped}
import services.tasktypes.TaskType
import services.tasks.TaskSettlement.Settled
import services.tasks.WorkerTaskMetrics.Outcome

/** What a task comes to from its handler's answer: a value, decided with no queue, observer or clock. */
class TaskSettlementDecideSpec extends AnyFlatSpec with Matchers {

  private val now         = Instant.parse("2026-11-30T12:00:00Z")
  private val maxAttempts = TaskWorker.MaxAttempts(3)
  private def task(attempts: Int) = Task("t1", TaskType.ScrapeChunk, "key", Map.empty, attempts)
  private def decide(outcome: scala.util.Try[HandlerOutcome], attempts: Int = 1, stopping: Boolean = false) =
    TaskSettlement.decide(task(attempts), outcome, stopping, maxAttempts, now)

  "A success" should "complete the task and fire the chain hook, even while stopping" in {
    decide(Success(Done)) shouldBe Settled.Complete(Outcome.Done, chained = true)
    decide(Success(Skipped), stopping = true) shouldBe Settled.Complete(Outcome.Skipped, chained = true)
  }

  "Anything else while stopping" should "hand the task back at once, its attempt given back" in {
    decide(Failure(new RuntimeException("interrupted")), stopping = true) shouldBe TaskSettlement.HandedBack
    decide(Success(Reschedule(Some("x"))), stopping = true) shouldBe TaskSettlement.HandedBack
  }

  "A reschedule" should "release the task on its backoff, charging the attempt" in {
    decide(Success(Reschedule(Some("503")))) shouldBe
      Settled.Release(Some("503"), Some(now.plusMillis(TaskWorker.retryBackoffFor(1).toMillis)), refundAttempt = false, Outcome.Rescheduled)
  }

  it should "exhaust the task past its attempts" in {
    decide(Success(Reschedule(Some("503"))), attempts = 3) shouldBe
      Settled.Complete(Outcome.Exhausted, chained = false,
        Seq("Task ScrapeChunk/key exhausted 3 attempts — dropping it (last error: 503)."))
  }

  "A deferral" should "hold the task to its own instant, capped at the longest backoff, refunding the attempt" in {
    val soon = now.plusSeconds(60)
    decide(Success(Deferred(Some("circuit open"), Some(soon)))) shouldBe
      Settled.Release(Some("circuit open"), Some(soon), refundAttempt = true, Outcome.Deferred)
    decide(Success(Deferred(None, Some(now.plusSeconds(86400))))) shouldBe
      Settled.Release(None, Some(now.plusMillis(TaskWorker.MaxBackoff.toMillis)), refundAttempt = true, Outcome.Deferred)
    decide(Success(Deferred(None, None)), attempts = 3) shouldBe
      Settled.Release(None, Some(now.plusMillis(TaskWorker.retryBackoffFor(3).toMillis)), refundAttempt = true, Outcome.Deferred)
  }

  "A deterministic failure" should "complete the task as permanent, without the chain hook" in {
    decide(Failure(new IllegalArgumentException("bad payload"))) shouldBe
      Settled.Complete(Outcome.Permanent, chained = false,
        Seq("Task ScrapeChunk/key failed permanently on attempt 1 — dropping it without retry, a retry would replay it: bad payload"))
  }

  "A transient failure" should "retry on the backoff, and past its attempts log both the failure and the exhaustion" in {
    val failure = new RuntimeException("timeout")
    decide(Failure(failure)) shouldBe
      Settled.Release(Some(tools.FailureText.of(failure)), Some(now.plusMillis(TaskWorker.retryBackoffFor(1).toMillis)),
        refundAttempt = false, Outcome.Failed, Seq("Task ScrapeChunk/key failed: timeout"))
    decide(Failure(failure), attempts = 3).warnings shouldBe Seq(
      "Task ScrapeChunk/key failed: timeout",
      s"Task ScrapeChunk/key exhausted 3 attempts — dropping it (last error: ${tools.FailureText.of(failure)}).")
  }
}
