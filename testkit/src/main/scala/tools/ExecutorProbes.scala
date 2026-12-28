package tools

import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{CountDownLatch, Executor, TimeUnit}

/** Shared concurrency probe for executor specs. Run `n` overlapping tasks
 *  across the given executors, each recording the peak number observed running
 *  at once, and return that peak. Every task sleeps while holding its slot, so
 *  an uncapped executor reaches `n` and a capped one tops out at the cap.
 *
 *  Lives in common test so both [[DaemonExecutorsSpec]] (common) and the
 *  worker's `SharedExecutionBudgetSpec` reuse it instead of each re-spelling the
 *  latch/peak bookkeeping. */
object ExecutorProbes {

  /** How many bodies run at once, and the most that did: each body wrapped in [[during]] (or [[holding]], which keeps its
   *  slot for `millis` so an overlap that would happen is observable) counts itself in and out. The one place the
   *  in-flight / peak bookkeeping is written. */
  final class InFlight {
    private val active = new AtomicInteger(0)
    private val most   = new AtomicInteger(0)

    def peak: Int = most.get

    def during[A](body: => A): A = {
      most.accumulateAndGet(active.incrementAndGet(), math.max)
      try body finally { val _ = active.decrementAndGet() }
    }

    def holding[A](millis: Long)(result: => A): A = during { Thread.sleep(millis); result }
  }

  def peakConcurrency(n: Int, executors: IndexedSeq[Executor]): Int = {
    val running = new InFlight
    val done    = new CountDownLatch(n)
    (0 until n).foreach { i =>
      executors(i % executors.size).execute { () =>
        try running.holding(60)(()) finally done.countDown()
      }
    }
    if !done.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) then
      throw new AssertionError(s"tasks did not finish within 30s (peak so far ${running.peak})")
    running.peak
  }
}
