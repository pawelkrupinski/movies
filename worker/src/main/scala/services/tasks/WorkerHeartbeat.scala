package services.tasks

import java.util.concurrent.ScheduledExecutorService

import scala.concurrent.duration.*
import scala.util.Try

import play.api.Logging
import tools.Stoppable
import tools.{PeriodicLoop, ThreadPools, TickRecorder, TickRun}

/**
 * Periodic one-line log of the task-queue depth — the worker's activity signal.
 *
 * When the worker's CPU credit balance collapses and steal spikes (see the
 * Grafana `kinowo-worker-cpu-starved` alert), the question is always *what was
 * it doing?* — and a CPU-credit drain is almost always a scrape/enrich BACKLOG
 * draining. The queue depth is the direct measure of that backlog, but until now
 * it was only visible live (the web queue-monitor page reading `queue.monitor()`)
 * and never landed in the logs, so a past episode couldn't be explained after the
 * fact. This drops `waiting`/`worked_on` counts into the worker log every minute
 * so a steal window can be correlated with the backlog that caused it (and, once
 * logs are shipped durably, answered post-hoc).
 */
class WorkerHeartbeat(
  queue:           TaskQueueMonitor,
  intervalSeconds: Long      = 60,
  now:             () => Long,
  // Where each beat is reported (`ScheduledTickStale`).
  ticks:           TickRecorder = TickRecorder.Unrecorded,
  threadPools:     ThreadPools
) extends Stoppable with Logging {

  // lazy: the pool is made when the heartbeat starts (or stops), never by building it (CLAUDE.md, "No IO at construction")
  private lazy val scheduler: ScheduledExecutorService = threadPools.scheduler("worker-heartbeat")

  // Wall-clock of the last scheduler firing — the worker's LIVENESS pulse. The
  // LivenessWatchdog reads it to tell a wedged JVM (heartbeat thread starved/dead,
  // e.g. the GC death-spiral that preceded the 2026-06-23 OOM, where the process
  // limped on but stopped doing anything) from a merely throttled one (the thread
  // keeps firing). Seeded to construction time so a freshly-built worker never
  // reads as stale before the first tick. Stamped at the TOP of each firing, ahead
  // of the queue-depth read, so a slow/hung Mongo `countByState` can't delay the
  // pulse — only an actually-stuck scheduler thread does.
  private val lastBeatMillis = new java.util.concurrent.atomic.AtomicLong(now())

  private lazy val loop = PeriodicLoop.repeating("worker-heartbeat", () => beat(), intervalSeconds.seconds, intervalSeconds.seconds, ticks, logger, scheduler)

  /** Wall-clock millis of the most recent heartbeat firing (or construction). */
  def lastTickMillis: Long = lastBeatMillis.get

  /** One heartbeat firing: stamp the liveness pulse, then log the queue depth —
   *  [[TickRun.Incomplete]] when the depth could not be read (logged as UNKNOWN, at WARN).
   *  Package-private so the test can drive it without the scheduler. */
  private[tasks] def beat(): TickRun = {
    lastBeatMillis.set(now())
    val counts = Try(queue.countByState())
    // A read that failed is retried at the next beat (and leaves the tick incomplete): a failure handled by policy, a WARN.
    if counts.isSuccess then logger.info(statusLine(counts)) else logger.warn(statusLine(counts))
    TickRun.completedWhen(counts.isSuccess)
  }

  /** The one-line summary of a queue-depth read. Package-private so the test can assert it
   *  without driving the scheduler. */
  private[tasks] def statusLine(counts: Try[Map[String, Long]]): String =
    counts match {
      case scala.util.Success(counts) =>
        val waiting  = counts.getOrElse(TaskState.Waiting, 0L)
        val workedOn = counts.getOrElse(TaskState.WorkedOn, 0L)
        s"worker heartbeat: queue waiting=$waiting worked_on=$workedOn (backlog=${waiting + workedOn})"
      // Unknown is its own reading: a pulse that went silent, or said "waiting=0", would
      // hide the one moment the queue could not be read.
      case scala.util.Failure(e) =>
        s"worker heartbeat: queue depth UNKNOWN (read failed: ${e.getClass.getSimpleName}: ${e.getMessage})"
    }

  def start(): Unit = {
    lastBeatMillis.set(now())
    loop.start()
    logger.info(s"WorkerHeartbeat started; logging queue depth every ${intervalSeconds}s.")
  }

  override def stop(): Unit = { scheduler.shutdown(); () }
}
