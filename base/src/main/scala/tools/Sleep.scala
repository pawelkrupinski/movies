package tools

import scala.concurrent.duration.FiniteDuration

/**
 * The blocking sleep a wait or a back-off is built on. A class that waits takes `sleep: FiniteDuration => Unit` (and,
 * when it bounds the wait, a [[Stopwatch]]) from its composition root, so a spec passes a sleep that steps its
 * stopwatch or records the delay instead of spending real time. [[Sleep.Blocking]] is the process's: the one
 * production `Thread.sleep`, which only the roots hand down (THE ONE SLEEP RULE: test/resources/sleep-exceptions.tsv).
 */
object Sleep {
  /** `Thread.sleep` for `duration`; an interrupt ends it with an `InterruptedException`, as `Thread.sleep` does. */
  val Blocking: FiniteDuration => Unit = duration => Thread.sleep(duration.toMillis)

  /** `sleep` taking its wait in milliseconds: the shape the HTTP pacers and the retries take (`sleep: Long => Unit`),
   *  built from the root's own sleep so the process keeps one. */
  def inMillis(sleep: FiniteDuration => Unit): Long => Unit =
    millis => sleep(FiniteDuration(millis, java.util.concurrent.TimeUnit.MILLISECONDS))

  /** [[Blocking]] in milliseconds. */
  val BlockingMillis: Long => Unit = inMillis(Blocking)
}
