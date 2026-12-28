package tools

import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.duration.FiniteDuration
import scala.concurrent.ExecutionContextExecutorService
import scala.util.control.NonFatal

import play.api.Logging

/**
 * An execution context plus the in-flight bookkeeping that tells when it has gone
 * quiet — so a caller can wait for the work to finish WITHOUT ending the pool.
 *
 * `ExecutorService` offers only the second half of that: `shutdown()` +
 * `awaitTermination` waits, and then permanently rejects everything after. Both
 * services that own an inline enrichment pool wanted the first half and had only
 * the second, so both spelt the same `shutdown(); while (!isTerminated) …` and both
 * inherited its one-way-door behaviour — see [[tools.Drainable]] for what that
 * cost the replay harness.
 *
 * The counter is incremented on the SUBMITTING thread, before the task can start, so
 * a `drain()` racing a `submit()` either sees the work or happens strictly before it
 * was offered. Work that enqueues further work onto the SAME pool is covered too: the
 * child increments before the parent decrements. Work that hands off to a DIFFERENT
 * pool is not, which is why the drain order (publishers before subscribers) still
 * matters and is still the caller's to choose.
 */
final class DrainablePool(executionContext: ExecutionContextExecutorService, stopwatch: Stopwatch,
                          // The wait between looks at what is still in flight: the root's `sleep`.
                          sleep: scala.concurrent.duration.FiniteDuration => Unit) extends Logging {

  private val inFlight = new AtomicInteger(0)

  /** Run `body` on the pool, counted so [[drain]] can wait for it. A `body` that throws is logged: nothing else sees it. */
  def submit(body: => Unit): Unit = {
    inFlight.incrementAndGet()
    executionContext.execute { () =>
      try body
      catch { case NonFatal(e) => logger.error(s"A pooled task failed: ${FailureText.of(e)}", e) }
      finally { inFlight.decrementAndGet(); () }
    }
  }

  /** Block until nothing submitted here is still running. The pool stays usable. */
  def drain(): Unit = while inFlight.get() > 0 do sleep(PollInterval)

  /** Drain for at most `within`, then end the pool, interrupting what still runs and dropping what
   *  is still queued. Returns how many submitted tasks were abandoned that way. After this every
   *  [[submit]] is rejected.
   *
   *  Bounded because it runs at shutdown inside a fixed stop window: an unbounded drain of a
   *  backlog ran past the pod's grace to the SIGKILL, and every close after it never happened.
   *  Only for work that is recomputable — whatever enqueued it must ask again later. */
  def stop(within: FiniteDuration): Int = {
    val started = stopwatch.start()
    while inFlight.get() > 0 && started.elapsed < within do sleep(PollInterval)
    val abandoned = inFlight.get()
    executionContext.shutdownNow()
    executionContext.awaitTermination(PollInterval.toMillis * 20, TimeUnit.MILLISECONDS)
    abandoned
  }

  /** Short enough that a drain of fast work isn't dominated by the wait, long enough
   *  that a drain of a real network lookup doesn't spin a core doing nothing. */
  private val PollInterval = scala.concurrent.duration.Duration(5, TimeUnit.MILLISECONDS)
}
