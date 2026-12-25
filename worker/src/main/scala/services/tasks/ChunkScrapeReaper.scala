package services.tasks

import java.time.{Clock, Instant}
import java.util.concurrent.{ScheduledExecutorService, TimeUnit}

import scala.concurrent.duration.*

import play.api.Logging
import services.schedule.{AlwaysClaimScheduledRunStore, OccurrenceKey, ScheduledRunStore}
import tools.Stoppable
import tools.{PeriodicLoop, ScheduledTick, TickRecorder}
import models.Enqueued

/**
 * The time-based half of a chunked scrape. The [[ChunkScrapeCoordinator]] reduces a run
 * the moment its last chunk finishes; what is left is one deadline per run:
 *
 *  - At `createdAt + staleAfter` a run that is still active is either COMPLETE (its last
 *    `TaskFinished` was lost — a restart, a dropped event) → its reduce is enqueued via the
 *    coordinator; or ABANDONED (a chunk that keeps failing, a lease that never came back)
 *    → a PARTIAL reduce over whatever landed, so one dead chunk degrades to a partial
 *    listing instead of losing the cinema. The next `ScrapeCinema` supersedes the run.
 *
 * Each deadline is a one-shot timer ([[ChunkRunDeadlines]]), armed by the planner as it starts the run
 * ([[ChunkRunDeadlines.arm]]); at that point one run doc is read. A timer lives in this process
 * only, so a SWEEP of every run doc recovers the ones whose timer died with a process (or
 * that another replica started): once at boot, by every process, and then hourly, by the
 * replica that claims the hour. It reduces the runs already complete or past their
 * deadline and arms the rest. This replaced a sweep every minute, which read every `scrape_runs` doc
 * sixty times an hour to act on a handful.
 *
 * No double reduce: a timer and a sweep (or two replicas) may both enqueue a run's reduce;
 * the queue drops the second by its dedup key, and the reduce handler skips a run that is
 * no longer active.
 */
class ChunkScrapeReaper(
  deadlines:    ChunkRunDeadlines,
  interval:     ChunkScrapeReaper.SweepInterval = ChunkScrapeReaper.SweepInterval(DefaultSweepInterval),
  initialDelay: ChunkScrapeReaper.InitialDelay = ChunkScrapeReaper.InitialDelay(DefaultInitialDelay),
  runStore:     ScheduledRunStore = AlwaysClaimScheduledRunStore,
  clock:        Clock,
  scheduler:    ScheduledExecutorService,
  ticks:        TickRecorder = TickRecorder.Unrecorded
) extends Stoppable with Logging {
  private val NoOffset = 0.seconds

  def start(): Unit = {
    scheduleBootSweep()
    startHourlySweeps()
    logger.info(s"ChunkScrapeReaper started — a deadline per chunked run, a sweep in ${initialDelay.value.toSeconds}s " +
      s"and then every ${interval.value.toMinutes}min.")
  }

  private def scheduleBootSweep(): Unit = {
    scheduler.schedule((() => ScheduledTick.logged("ChunkScrapeReaper boot sweep", logger)(sweep(clock.instant()))): Runnable,
      initialDelay.value.toMillis, TimeUnit.MILLISECONDS)
    ()
  }

  private def startHourlySweeps(): Unit =
    PeriodicLoop.repeating("chunk-scrape-reaper", () => sweepIfClaimed(clock.instant()).run, interval.value, initialDelay.value + interval.value, ticks,
      logger, scheduler, pacing = PeriodicLoop.Pacing.FixedDelay).start()

  private[tasks] def sweepIfClaimed(now: Instant): Enqueued = {
    val key = OccurrenceKey.at("chunk-scrape", now.toEpochMilli, interval.value, NoOffset)
    if (runStore.claim(key)) sweep(now) else Enqueued.Zero
  }

  /** [[ChunkRunDeadlines.sweep]] at `now`, the task's one read of the clock. Public so tests drive it directly. */
  def sweep(now: Instant): Enqueued = deadlines.sweep(now)

  override def stop(): Unit = { scheduler.shutdown(); () }
}

object ChunkScrapeReaper {
  private val DefaultSweepInterval = 1.hour
  private val DefaultInitialDelay = 45.seconds
  /** How often the backstop sweeps every run for ones whose deadline no live process holds. */
  final case class SweepInterval(value: FiniteDuration) extends AnyVal
  /** How long after `start()` the boot sweep runs. */
  final case class InitialDelay(value: FiniteDuration) extends AnyVal
}
