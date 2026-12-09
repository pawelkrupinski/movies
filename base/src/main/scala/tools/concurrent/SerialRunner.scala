package tools.concurrent

import java.util.concurrent.{CompletableFuture, ConcurrentLinkedQueue, ExecutionException}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

/**
 * A single-writer queue: tasks run ONE at a time, in submission order, on whichever submitting thread
 * finds the queue idle (no thread of its own, no monitor, no lock held while a task runs). What a
 * `synchronized` block guarding a multi-step section over state owned by this runner used to be, with the
 * difference that a thread which submits while another drains does not park on a monitor: [[submit]] hands the task
 * over and returns, [[run]] waits only on its OWN task's completion.
 *
 * A task submitted from inside a running task (the draining thread) runs at once, inline -- reentrant
 * like the monitor it replaces.
 */
final class SerialRunner {
  private val queue    = new ConcurrentLinkedQueue[Runnable]
  private val draining = new AtomicBoolean(false)
  private val owner    = new AtomicReference[Option[Thread]](None)

  /** Queue `task` and run it, with every task queued before it, unless another thread is already
   *  draining -- which then runs it. Returns without waiting for it. */
  def submit(task: => Unit): Unit =
    if (owner.get.exists(_ eq Thread.currentThread)) task
    else { queue.add(() => task); drain() }

  /** [[submit]] `task` and wait for its result (a failure is rethrown here). */
  def run[A](task: => A): A =
    if (owner.get.exists(_ eq Thread.currentThread)) task
    else {
      val done = new CompletableFuture[A]
      queue.add(() => try done.complete(task) catch { case scala.util.control.NonFatal(e) => done.completeExceptionally(e) })
      drain()
      try done.get() catch { case e: ExecutionException => throw e.getCause }
    }

  @scala.annotation.tailrec
  private def runQueued(): Unit = Option(queue.poll()) match {
    case Some(next) => next.run(); runQueued()
    case None       => ()
  }

  private def drain(): Unit = {
    var again = true
    while (again && draining.compareAndSet(false, true)) {
      owner.set(Some(Thread.currentThread))
      try {
        runQueued()
      } finally { owner.set(None); draining.set(false) }
      again = !queue.isEmpty
    }
  }
}
