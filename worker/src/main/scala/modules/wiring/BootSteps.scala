package modules.wiring

import scala.concurrent.duration.FiniteDuration

import play.api.Logging
import tools.Stopwatch

/**
 * A worker boot's steps, each timed, and the slow ones run off the boot path.
 *
 * A US restart took 60–97 s to start its TaskWorker and 128–164 s to log "Worker up", and the log
 * could not say where: the read-model projector's seed ran 28–57 s with no line at all. Each step
 * is now timed and the boot ends with one line naming what each cost — so the next slow step is
 * read off the log, not guessed.
 *
 * `inBackground` runs a step on a pool the wiring hands it and moves on: for a step nothing after it
 * in the boot needs, whose own work can catch up (the projector resumes its change stream from a
 * persisted token, so a write made while it seeds is replayed, not lost).
 */
final class BootSteps(scope: String, stopwatch: Stopwatch) extends Logging {
  private val timings = new java.util.concurrent.ConcurrentLinkedQueue[(String, FiniteDuration)]()

  def step[A](name: String)(body: => A): A = {
    val timed = stopwatch.timed(body)
    timings.add(name -> timed.elapsed)
    timed.value
  }

  /** `body` on `background` (a pool the wiring owns), its failure logged here; the future ends when the step does. */
  def inBackground(background: java.util.concurrent.Executor, name: String)(body: => Unit): java.util.concurrent.CompletableFuture[Void] =
    java.util.concurrent.CompletableFuture.runAsync(() => {
      val started = stopwatch.start()
      try { body; logger.info(f"[$scope] boot step $name (background) done in ${started.seconds}%.1fs") }
      catch { case scala.util.control.NonFatal(e) => logger.error(s"[$scope] boot step $name (background) failed: ${e.getMessage}", e) }
    }, background)

  /** Every foreground step, slowest first, and their total. */
  def summary: String = {
    val steps   = timings.toArray(Array.empty[(String, FiniteDuration)]).toSeq
    val total   = steps.iterator.map(_._2.toNanos).sum / 1e9
    val slowest = steps.sortBy(-_._2.toNanos).take(8).map { case (name, took) => f"$name ${took.toNanos / 1e9}%.1fs" }
    f"[$scope] boot steps took $total%.1fs: ${slowest.mkString(", ")}"
  }
}
