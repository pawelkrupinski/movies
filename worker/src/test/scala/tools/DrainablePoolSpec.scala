package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.{CountDownLatch, Executors}
import scala.concurrent.ExecutionContext
import scala.concurrent.duration.DurationInt

class DrainablePoolSpec extends AnyFlatSpec with Matchers {

  // `stopwatch` is the real monotonic clock where the drain's deadline is the point (the budget must elapse while a task
  // never ends), and a frozen one where the work finishes by itself.
  private def singleThreadPool(stopwatch: Stopwatch) = new DrainablePool(ExecutionContext.fromExecutorService(Executors.newSingleThreadExecutor()), stopwatch, sleep = tools.Sleep.Blocking)

  // A shutdown drain used to wait for every SUBMITTED task, queued ones included, however long the
  // backlog: past the pod's 30 s grace to the SIGKILL, skipping every close after it. What is queued
  // at shutdown is recomputable, so the drain gets a deadline and the rest is dropped, counted.
  "stop" should "drain within its budget, then abandon the backlog and say how much" in {
    val never = new CountDownLatch(1)
    val pool  = singleThreadPool(Stopwatch.System)
    (1 to 4).foreach(_ => pool.submit(never.await())) // one running, three queued behind it
    // a drain waiting on the backlog would wait on `never` for good: it must answer at all, not within a guessed time
    val dropped = Answered.at("a drain with a running task that never ends")(pool.stop(within = 200.millis))
    dropped shouldBe 4
  }

  it should "drop nothing when the work finishes inside the budget" in {
    val pool = singleThreadPool(SpecStopwatch.Frozen)
    (1 to 3).foreach(_ => pool.submit(()))
    pool.stop(within = 5.seconds) shouldBe 0
  }

  // A submitted task's failure used to end in a Future nobody read: the work was gone and nothing said so.
  it should "log a task that throws at ERROR, and still count it done" in {
    val pool  = singleThreadPool(SpecStopwatch.Frozen)
    val lines = LogCapture.capture(classOf[DrainablePool].getName) {
      pool.submit(throw new IllegalStateException("boom"))
      pool.stop(within = 5.seconds) shouldBe 0
    }
    lines.map(line => (line.getLevel, line.getFormattedMessage)) shouldBe
      Seq((ch.qos.logback.classic.Level.ERROR, "A pooled task failed: boom"))
  }
}
