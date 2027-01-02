package tools

import java.util.concurrent.{CompletableFuture, ExecutorService, TimeUnit}

import scala.concurrent.duration.*

import play.api.Logging

/** What a lent executor's queued and running tasks get when the loan ends. */
enum LoanEnd {
  /** `shutdown`: what was submitted runs to its end. */
  case FinishSubmitted
  /** `shutdownNow`: what runs is interrupted, and what never started is cancelled, releasing whoever waits on it. */
  case Interrupt
}

/** An executor one method makes, lent to `use` and shut down when it ends, however it ends.
 *
 *  Not `Using.resource(pool)`: since JDK 19 an `ExecutorService` is `AutoCloseable`, and its `close()` waits up to a
 *  day for what still runs. The loan never waits: the caller moves on at once with what `use` returned or threw. A task
 *  still running `overdueAfter` the shutdown is an ERROR -- it ignored its interrupt or outran its own budget, and its
 *  thread and what it holds may leak. */
object ExecutorLoan extends Logging {

  def apply[E <: ExecutorService, A](name: String, pool: E, end: LoanEnd, overdueAfter: FiniteDuration)(use: E => A): A =
    try use(pool)
    finally {
      shutDown(pool, end)
      watch(name, pool, overdueAfter)
    }

  private def shutDown(pool: ExecutorService, end: LoanEnd): Unit = end match {
    case LoanEnd.FinishSubmitted => pool.shutdown()
    case LoanEnd.Interrupt       => pool.shutdownNow().forEach(DaemonExecutors.cancelUnrun)
  }

  // on the JDK's own delayer: no thread of ours to make or to stop
  private def watch(name: String, pool: ExecutorService, overdueAfter: FiniteDuration): Unit =
    if !pool.isTerminated then
      CompletableFuture.delayedExecutor(overdueAfter.toMillis, TimeUnit.MILLISECONDS)
        .execute(() => report(name, pool, overdueAfter))

  private def report(name: String, pool: ExecutorService, overdueAfter: FiniteDuration): Unit =
    if !pool.isTerminated then // reread: whether it has ended by the bound is the question
      logger.error(s"$name: a task still ran $overdueAfter after its executor was shut down; its thread may leak")
}
