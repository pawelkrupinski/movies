package services.tasks

import java.time.Clock
import java.util.concurrent.{ScheduledExecutorService, TimeUnit}

import scala.concurrent.duration.*

import play.api.Logging
import services.schedule.{AlwaysClaimScheduledRunStore, OccurrenceKey, ScheduledRunStore}
import tools.Stoppable
import tools.{ThreadPools, ScheduledTick, TickRecorder, TickRun}
import models.Enqueued

/**
 * A recurring, cluster-claimed ENQUEUER: every `interval` (first after `initialDelay`) it puts
 * work on the task queue through `enqueue` — only if this machine wins the window's occurrence
 * claim ([[ScheduledRunStore]]), so each window enqueues once across every replica. The work
 * itself runs on the TaskWorker with the rest of the pipeline's metrics, retries and pool bound;
 * this only decides WHEN.
 *
 * `interval` is BY-NAME so an `/admin/config` flip applies on the next cycle. `enqueue` says what its enqueues came
 * to: a run one of whose enqueues the queue could not answer is not a completed one ([[Enqueued.run]]).
 *
 * `timing` says when the ticks after the boot tick fire: `interval` after the last one
 * (`FromBoot`), or at the start of each window, `Aligned(offset)` past the epoch-aligned boundary —
 * a daily job at a fixed time of day, whenever the replicas were deployed. An aligned reaper's boot
 * tick still claims the CURRENT window, so a window every replica slept through runs on boot.
 *
 * `ready` holds every tick until what `enqueue` reads has loaded (the freshness stamps a corpus reaper reads due-ness
 * off): asked BEFORE the claim, so a replica not ready yet leaves the window to one that is, and a held tick completes.
 */
class ClaimedEnqueueReaper(
  occurrence:   String,
  enqueue:      () => Enqueued,
  interval:     => FiniteDuration,
  initialDelay: FiniteDuration,
  runStore:     ScheduledRunStore = AlwaysClaimScheduledRunStore,
  clock:        Clock,
  timing:       ClaimedEnqueueReaper.Timing = ClaimedEnqueueReaper.Timing.FromBoot,
  // Where each completed run is reported (`ScheduledTickStale`).
  ticks: TickRecorder = TickRecorder.Unrecorded,
  // Where the reaper's scheduler comes from (named after it); a spec hands in a stepped one.
  threadPools: ThreadPools,
  // Whether a tick may run yet: asked before the claim (see the class doc). Always, by default.
  ready: () => Boolean = () => true,
  // The name its runs are recorded under (`ScheduledTickStale`) and its scheduler is named: the occurrence's (its
  // scheduler `<occurrence>-reaper`) by default.
  recordedAs: Option[String] = None
) extends Stoppable with Logging {
  private val NoOffset = 0.seconds

  private val tick: String = recordedAs.getOrElse(occurrence)

  // lazy: the pool is made when the reaper starts (or stops), never by building it (CLAUDE.md, "No IO at construction")
  private lazy val scheduler: ScheduledExecutorService = threadPools.scheduler(recordedAs.getOrElse(s"$occurrence-reaper"))

  def start(): Unit = {
    scheduleNext(initialDelay)
    ticks.started(tick, interval, initialDelay)
    logger.info(s"$tick reaper started: enqueue once per ${interval.toSeconds}s.")
  }

  /** Self-rescheduling tick: enqueue, then schedule the next reading `interval` afresh. */
  private def scheduleNext(delay: FiniteDuration): Unit = {
    scheduler.schedule((() => {
      ScheduledTick.recorded(tick, interval, logger, ticks)(tickIfClaimed(clock.millis()).getOrElse(TickRun.Completed))
      scheduleNext(nextDelay(clock.millis(), interval)) // reread: the run may have taken long; an aligned tick is timed from where it ended
    }): Runnable, delay.toMillis, TimeUnit.MILLISECONDS)
    ()
  }

  /** Enqueue only if this machine is ready and wins the current window's occurrence claim: the run, or `None` when
   *  not ready yet or another replica holds the window (a no-op, which completes). Package-private so tests can drive
   *  it directly. */
  private[services] def tickIfClaimed(nowMillis: Long): Option[TickRun] =
    if (!ready()) None
    else {
      val key = OccurrenceKey.at(occurrence, nowMillis, interval, offset)
      Option.when(runStore.claim(key))(enqueue().run)
    }

  /** How long until the tick after this one, `now` being the time it ended and `every` the interval read then. Package-private so tests can read it. */
  private[tasks] def nextDelay(now: Long, every: FiniteDuration): FiniteDuration = timing match {
    case ClaimedEnqueueReaper.Timing.FromBoot => every
    case ClaimedEnqueueReaper.Timing.Aligned(_) =>
      (OccurrenceKey.windowStart(now, every, offset) + every.toMillis - now).millis + ClaimedEnqueueReaper.Timing.Margin
  }

  private def offset: FiniteDuration = timing match {
    case ClaimedEnqueueReaper.Timing.Aligned(offset) => offset
    case ClaimedEnqueueReaper.Timing.FromBoot        => NoOffset
  }

  override def stop(): Unit = { scheduler.shutdown(); () }
}

object ClaimedEnqueueReaper {
  sealed trait Timing
  object Timing {
    /** Each tick `interval` after the last, the first `initialDelay` after boot. */
    case object FromBoot extends Timing
    /** Each tick at the start of a window, `offset` past the epoch-aligned boundary. */
    final case class Aligned(offset: FiniteDuration) extends Timing
    /** How far past a window's start an aligned tick fires: a timer that fires a little early
     *  would otherwise claim the window just ended, already claimed, and skip a whole period. */
    val Margin: FiniteDuration = 1.second
  }
}
