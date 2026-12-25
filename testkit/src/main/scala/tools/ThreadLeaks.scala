package tools

import tools.LibraryEquality.given

import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

/** Threads a spec's subject started and did not end: what a composition root's `stop()` must leave none of. */
object ThreadLeaks {

  /** The non-daemon threads `body` started that are still alive once each has had `grace` to end (joined, not slept
   *  on: a thread that ends at once costs nothing). `body` runs on a thread of a group of its own, which every thread
   *  it starts inherits — and every pool thread a factory it built starts later — so a thread another suite starts in
   *  the same JVM meanwhile is not taken for one of its own: told apart only by "started since", a parallel suite's
   *  `pool-47-thread-1` failed WorkerWiringLifecycleSpec on main (run 37169457102). Throws what `body` throws. */
  def of(body: => Unit, grace: FiniteDuration = 5.seconds): Seq[String] = {
    val group   = new ThreadGroup("thread-leaks")
    val failure = new AtomicReference(Option.empty[Throwable])
    // The body runs in a ThreadGroup of its own so the threads it leaks can be told apart: only a raw thread takes a group.
    val runner  = Thread.ofPlatform().group(group).name("thread-leaks-body").start(() => failure.set(AnyThrowable.captured(body).left.toOption))
    runner.join()
    failure.get.foreach[Unit](throw _)
    val started = Thread.getAllStackTraces.keySet.asScala.toSeq
      .filter(t => !t.isDaemon && t != runner && Option(t.getThreadGroup).exists(g => g == group || group.parentOf(g)))
    started.foreach(_.join(grace.toMillis))
    started.filter(_.isAlive).map(_.getName).sorted
  }
}
