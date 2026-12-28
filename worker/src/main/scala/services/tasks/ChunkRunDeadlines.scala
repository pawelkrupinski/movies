package services.tasks

import java.time.{Clock, Instant}
import java.util.concurrent.{ConcurrentHashMap, RejectedExecutionException, ScheduledExecutorService, TimeUnit}

import play.api.Logging
import tools.ScheduledTick
import models.Enqueued

/**
 * One deadline per chunked run, at `createdAt + staleAfter`, held in this process as a one-shot timer:
 * at it, a run still active is either COMPLETE (its last `TaskFinished` was lost) or ABANDONED, and is
 * reduced through the [[ChunkScrapeCoordinator]] — in full or in part. A [[sweep]] of every run doc
 * recovers the runs whose timer died with a process ([[ChunkScrapeReaper]] runs it).
 */
final class ChunkRunDeadlines(
  store:       ChunkScrapeStore,
  coordinator: ChunkScrapeCoordinator,
  staleAfter:  ChunkScrapePlanner.RunTimeout = ChunkScrapePlanner.RunTimeout(ChunkScrapePlanner.DefaultRunTimeout),
  clock:       Clock,
  scheduler:   ScheduledExecutorService
) extends Logging {

  /** runIds with a deadline pending in this process, so a sweep does not arm a second. */
  private val armed = ConcurrentHashMap.newKeySet[ChunkRunId]()

  /** Arm `run`'s deadline in this process, unless it already has one here. */
  def arm(run: ChunkRun, now: Instant): Unit =
    if armed.add(run.runId) then schedule(run, ChunkRunDeadlines.delayMillis(deadlineOf(run), now))

  /** Run `run`'s deadline after `delay`; a scheduler already stopping takes none, and the run is left to the sweep. */
  private def schedule(run: ChunkRun, delay: Long): Unit =
    try {
      scheduler.schedule((() => ScheduledTick.logged(s"ChunkScrapeReaper deadline ${run.cinema}", logger) {
        armed.remove(run.runId)
        atDeadline(run.cinema, run.runId)
      }): Runnable, delay, TimeUnit.MILLISECONDS)
      ()
    } catch { case _: RejectedExecutionException => armed.remove(run.runId); () } // stopping

  /** The run's deadline has passed: reduce it if it is still the cinema's active run. */
  private def atDeadline(cinema: String, runId: ChunkRunId): Unit =
    store.activeRun(cinema).filter(_.runId == runId).foreach(reduceIfDue(_, clock.instant()))

  /** Reduce every active run that is complete or past its deadline, and arm the deadline of
   *  every other. Returns how many reduces were enqueued, and how many enqueues failed (a
   *  sweep with any is not a completed run). */
  def sweep(now: Instant): Enqueued = {
    val n = store.activeRuns().foldLeft(Enqueued.Zero)(_ + reduceIfDue(_, now))
    n.addedNote(count => s"ChunkScrapeReaper enqueued $count reduce task(s).").foreach(note => logger.info(note))
    n.failedNote(count => s"ChunkScrapeReaper: $count reduce enqueue(s) failed; the next sweep tries again.").foreach(note => logger.warn(note))
    n
  }

  /** The full reduce when every chunk landed (its last completion was lost), the partial
   *  one once past its deadline — and otherwise the deadline, armed. */
  private def reduceIfDue(run: ChunkRun, now: Instant): Enqueued = {
    val stored = store.storedKeys(run.cinema, run.runId)
    ChunkRunDeadlines.due(run, stored, now, staleAfter.value) match {
      case ChunkRunDeadlines.Due.Complete  => coordinator.maybeReduce(run.cinema, run.runId, now)
      case ChunkRunDeadlines.Due.Abandoned =>
        logger.error(s"${run.cinema} run ${run.runId} abandoned (${stored.size}/${run.expectedKeys.size} chunks) — partial reduce")
        coordinator.reducePartial(run, now)
      case ChunkRunDeadlines.Due.Pending   => arm(run, now); Enqueued.Zero
    }
  }

  private def deadlineOf(run: ChunkRun): Instant = run.createdAt.plusMillis(staleAfter.value.toMillis)
}

object ChunkRunDeadlines {
  /** What a run at its deadline (or in a sweep) is owed: the full reduce, the partial one, or its timer. */
  enum Due { case Complete, Abandoned, Pending }

  /** Complete when every expected chunk is `stored` (its last completion was lost), abandoned once past `staleAfter`, otherwise pending. */
  private[tasks] def due(run: ChunkRun, stored: Set[String], now: Instant, staleAfter: scala.concurrent.duration.FiniteDuration): Due =
    if run.expectedKeys.toSet.subsetOf(stored) then Due.Complete
    else if run.isStale(now, staleAfter) then Due.Abandoned
    else Due.Pending

  /** Milliseconds from `now` to `deadline`, plus one so the timer fires after it, never before; zero once past. */
  private[tasks] def delayMillis(deadline: Instant, now: Instant): Long =
    math.max(0L, deadline.toEpochMilli - now.toEpochMilli + 1)
}
