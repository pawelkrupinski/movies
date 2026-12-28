package tools

import java.util.concurrent.{ScheduledExecutorService, Semaphore, TimeUnit}

import scala.concurrent.duration.FiniteDuration

/**
 * Turns handed out at a pace: [[await]] blocks its caller until the next turn comes round. A paced run (a lookup fill
 * round's live asks) takes a turn before every ask but its first and [[close]]s its turns when it ends.
 *
 * [[Turns.scheduled]] is the process's: a managed scheduler's tick hands out one turn per pace, at most one held for a
 * caller not yet waiting, so a run that falls behind is not then let through in a burst. Nothing sleeps: the caller
 * waits on the turn itself, and the root's stop -- the scheduler shut, the run's thread interrupted -- ends the wait.
 */
trait Turns extends AutoCloseable {
  /** Block until the next turn. */
  def await(): Unit
  /** No more turns: the pace's tick is stopped. */
  def close(): Unit
}

object Turns {

  /** Turns at a pace ticked by `scheduler`: the first one `pace` after they are made, then one every `pace`. A pace of
   *  nothing waits for nothing. */
  def scheduled(scheduler: ScheduledExecutorService): FiniteDuration => Turns =
    pace => if pace.toMillis <= 0L then Unpaced(pace) else new Ticked(scheduler, pace)

  /** Turns that never wait: a replay's, whose asks reach no host. */
  val Unpaced: FiniteDuration => Turns = _ => new Turns {
    def await(): Unit = ()
    def close(): Unit = ()
  }

  private final class Ticked(scheduler: ScheduledExecutorService, pace: FiniteDuration) extends Turns {
    private val ready = new Semaphore(0)
    // The one producer: a periodic task never overlaps itself, so the check and the release cannot race another tick.
    private val tick = scheduler.scheduleAtFixedRate(() => if ready.availablePermits == 0 then ready.release(),
      pace.toMillis, pace.toMillis, TimeUnit.MILLISECONDS)
    def await(): Unit = ready.acquire()
    def close(): Unit = { tick.cancel(false); () }
  }
}
