package tools

import java.util.concurrent.{CompletableFuture, CountDownLatch, ExecutorService, TimeUnit}

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ExecutorLoanSpec extends AnyFlatSpec with Matchers {

  private def oneThread(): ExecutorService = DaemonExecutors.boundedPool("loan-spec", 1, 10, WhenFull.WaitForRoom)

  "ExecutorLoan" should "answer what `use` returns without waiting, the submitted tasks still run to their end" in {
    val pool    = oneThread()
    val release = new CompletableFuture[Unit]()
    val queued = ExecutorLoan("finishing", pool, LoanEnd.FinishSubmitted, 1.minute) { executor =>
      executor.execute(() => release.join())
      executor.submit(() => "ran")
    }
    pool.isShutdown shouldBe true
    pool.isTerminated shouldBe false
    release.complete(())
    queued.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe "ran"
  }

  it should "interrupt what runs and cancel what never started under `Interrupt`" in {
    val pool    = oneThread()
    val started = new CountDownLatch(1)
    val queued = ExecutorLoan("interrupting", pool, LoanEnd.Interrupt, 1.minute) { executor =>
      executor.submit((() => { started.countDown(); new CountDownLatch(1).await() }): Runnable)
      val never = executor.submit(() => "never")
      started.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      never
    }
    queued.isCancelled shouldBe true
    pool.awaitTermination(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
  }

  it should "log at ERROR a task that ignores its interrupt past the bound" in {
    val pool    = oneThread()
    val release = new CompletableFuture[Unit]()
    val started = new CountDownLatch(1)
    val errors = LogCapture.errorsAwaiting("tools.ExecutorLoan", 1) {
      ExecutorLoan("deaf-pool", pool, LoanEnd.Interrupt, 20.millis) { executor =>
        executor.execute(() => { started.countDown(); release.join() })
        started.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      }
    }
    release.complete(())
    errors.filter(_.startsWith("deaf-pool:")) should have size 1
  }

  it should "pass on what `use` throws, the executor shut down" in {
    val pool = oneThread()
    the[IllegalStateException] thrownBy ExecutorLoan("throwing", pool, LoanEnd.FinishSubmitted, 1.minute)(_ =>
      throw new IllegalStateException("boom")) should have message "boom"
    pool.isShutdown shouldBe true
  }
}
