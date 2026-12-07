import java.util.concurrent.{Executors, ScheduledExecutorService, ThreadFactory, TimeUnit}
import java.util.concurrent.atomic.AtomicReference

import scala.jdk.CollectionConverters._

/**
 * Ends the wait for a forked test JVM that died without finishing, so sbt returns non-zero in seconds instead of never.
 *
 * WHAT HUNG (reproduced 2026-12-07, ci-runner run 47674000217: an OOM at 16:44:45, cancelled by hand at 18:22). With
 * `-XX:+ExitOnOutOfMemoryError` the fork exits at once, so its ScalaTest reporter never sends its final message. ScalaTest's
 * listener for the fork's events (a thread of the SERVER JVM, `Framework$Skeleton$1$React.tryReact`) loops back to
 * `ServerSocket.accept()` for a reconnect that never comes, and sbt's `ScalaTestRunner.done()` joins that thread
 * for ever. The dead fork leaves no sign sbt reads: the exit code was already logged, and no socket read times out.
 *
 * THE FIX. A forked run's `done()` is called after its JVM has exited and returns at once when the fork finished
 * cleanly. A thread still inside `done()` while no `sbt.ForkMain` child is alive for [[Grace]] is therefore waiting for
 * a dead fork: say so, and interrupt it, which fails the task. One daemon scheduler per server JVM, started by the first
 * test group's setup; the decision is the pure [[overdue]].
 */
object ForkDeathWatchdog {
  val Grace: Long = TimeUnit.SECONDS.toMillis(30)
  private val Poll = 5L

  /** The frame of the wait on the fork's listener thread. */
  private val DoneFrame = "org.scalatest.tools.Framework$ScalaTestRunner"

  /** The threads blocked in `done()` for longer than `grace` while no fork lives, and the blocked-since times to carry
   *  to the next poll (a thread leaving `done()` leaves the map). */
  def overdue[T](blocked: Set[T], forkAlive: Boolean, since: Map[T, Long], now: Long, grace: Long): (Map[T, Long], Seq[T]) = {
    val kept = if (forkAlive) Map.empty[T, Long] else blocked.map(t => t -> since.getOrElse(t, now)).toMap
    (kept, kept.collect { case (thread, from) if now - from >= grace => thread }.toSeq)
  }

  private def blockedInDone(): Set[Thread] =
    Thread.getAllStackTraces.asScala.collect {
      case (thread, frames) if frames.exists(f => f.getClassName == DoneFrame && f.getMethodName == "done") => thread
    }.toSet

  private def forkAlive(): Boolean =
    ProcessHandle.current.descendants.anyMatch(_.info.commandLine.filter(_.contains("sbt.ForkMain")).isPresent)

  private final class Watch(label: String) extends Runnable {
    private val since = new AtomicReference(Map.empty[Thread, Long])
    def run(): Unit =
      try {
        val (kept, dead) = overdue(blockedInDone(), forkAlive(), since.get, System.currentTimeMillis, Grace)
        since.set(kept)
        dead.foreach { thread =>
          System.err.println(s"[error] forked test JVM of $label exited without finishing its run (out of memory? see target/oom-*.hprof); failing the task")
          thread.interrupt()
        }
      } catch { case e: Exception => System.err.println(s"[warn] fork-death watchdog failed: $e") }
  }

  /** One scheduler for the server JVM's life: its single daemon thread costs a poll every few seconds. */
  private lazy val scheduler: ScheduledExecutorService = Executors.newSingleThreadScheduledExecutor((task: Runnable) => {
    val thread = new Thread(task, "fork-death-watchdog"); thread.setDaemon(true); thread
  }: Thread)
  private val started = new AtomicReference(Set.empty[String])

  /** A test group's setup: the watch for `label` ("web/Test"), once per label. */
  def start(label: String): Unit =
    if (started.getAndUpdate(_ + label).contains(label)) () else {
      scheduler.scheduleWithFixedDelay(new Watch(label), Poll, Poll, TimeUnit.SECONDS)
      ()
    }
}
