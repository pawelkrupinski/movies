package tools

import java.time.Instant

import scala.compiletime.asMatchable
import scala.concurrent.duration.FiniteDuration
import scala.util.control.NonFatal

import play.api.Logger

/**
 * One run of a scheduled tick whose failure must not cancel the schedule — and must not vanish
 * either. The schedulers used to wrap each tick in a bare `Try(...)`, which kept the next run
 * coming but dropped the exception unlogged: a reaper failing on every tick looked exactly like
 * one with nothing to do. Fatal errors and interrupts still escape, as they did through `Try`.
 *
 * [[recorded]] also tells a [[TickRecorder]] each run that ran to its end, which is what the
 * `ScheduledTickStale` alerts (infra/nix/files/monitoring/rules/scheduled-ticks.rules) read: a loop
 * whose scheduler died, whose tick hangs, or whose tick throws every time stops completing, and
 * nothing else it publishes says so. A tick that catches its own failure says so by returning
 * [[TickRun.Incomplete]].
 */
object ScheduledTick {
  def logged[A](name: String, logger: Logger)(tick: => A): Unit =
    try { val _ = tick }
    catch { case NonFatal(e) => logger.error(s"$name tick failed: $e", e) }

  /** [[logged]], and `ticks.completed(name, interval, at)` when the run returned rather than threw — and did not return
   *  [[TickRun.Incomplete]]. The run carries no instant of its own, so `at` is the recorder's [[TickRecorder.now]], read once, where the run ended. */
  def recorded[A](name: String, interval: => FiniteDuration, logger: Logger, ticks: TickRecorder)(tick: => A): Unit =
    try {
      (tick: Any).asMatchable match {
        case _: TickRun.Incomplete.type => ()
        case _                          => ticks.completed(name, interval, ticks.now())
      }
    }
    catch { case NonFatal(e) => logger.error(s"$name tick failed: $e", e) }
}

/**
 * What a tick that handles its own failure says of a run to [[ScheduledTick.recorded]]. A failure it caught and
 * logged, a read that could not complete, a write that failed: [[TickRun.Incomplete]], not a completed run. A
 * deliberate no-op (nothing due, not seeded yet, the window claimed by another replica) is [[TickRun.Completed]]: the
 * loop ran, and a healthy standby must not go stale.
 */
enum TickRun derives CanEqual {
  case Completed, Incomplete
}

object TickRun {
  def completedWhen(complete: Boolean): TickRun = if complete then Completed else Incomplete
}

/**
 * Where a periodic loop says it is alive: `started` once its schedule is armed, its first run due
 * `firstRunIn` from now; `completed` after every run that returned, stamped `at` (the run's one clock read, taken by the caller). `interval` is how often the
 * loop means to run, so one alert can hold every loop to a few of its OWN periods. Neither call may
 * throw.
 */
trait TickRecorder {
  def started(tick: String, interval: FiniteDuration, firstRunIn: FiniteDuration): Unit
  def completed(tick: String, interval: FiniteDuration, at: Instant): Unit
  /** The instant a completion is stamped with when its run holds none of its own ([[ScheduledTick.recorded]], whose runs are
   *  by-name bodies): the recorder's one clock, read once a completion. A tick that reads the clock itself passes that
   *  instant to `completed` instead and never calls this. */
  def now(): Instant
}

object TickRecorder {
  /** Records nothing: for a spec, a tool, or a dev-only loop no alert watches. */
  val Unrecorded: TickRecorder = new TickRecorder {
    def started(tick: String, interval: FiniteDuration, firstRunIn: FiniteDuration): Unit = ()
    def completed(tick: String, interval: FiniteDuration, at: Instant): Unit = ()
    def now(): Instant = Instant.EPOCH
  }

  /** `ticks`' `started` only: for a schedule that merely hands its run elsewhere (an executor), whose work reports its
   *  own completion. Recorded at the hand-off, a run that hangs or fails every time would never go stale. */
  def completedByTheWork(ticks: TickRecorder): TickRecorder = new TickRecorder {
    def started(tick: String, interval: FiniteDuration, firstRunIn: FiniteDuration): Unit = ticks.started(tick, interval, firstRunIn)
    def completed(tick: String, interval: FiniteDuration, at: Instant): Unit = ()
    def now(): Instant = Instant.EPOCH   // its `completed` discards the stamp: no clock to read for it
  }
}
