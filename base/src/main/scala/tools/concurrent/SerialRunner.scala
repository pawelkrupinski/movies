package tools.concurrent

import java.util.concurrent.{ConcurrentLinkedQueue, ExecutionException, FutureTask}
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
 *
 * Whatever a task throws, an interrupt or a fatal error included, the tasks queued behind it still run: left in the
 * queue, their callers waited for ever (Record scrape fixtures #247, a probe interrupted while it drained).
 */
final class SerialRunner {
  private val queue    = new ConcurrentLinkedQueue[Runnable]
  private val draining = new AtomicBoolean(false)
  private val owner    = new AtomicReference[Option[Thread]](None)

  private def onDrainingThread: Boolean = owner.get.filter(_ eq Thread.currentThread).nonEmpty

  /** Queue `task` and run it, with every task queued before it, unless another thread is already
   *  draining -- which then runs it. Returns without waiting for it; a failure is thrown to the thread that drained. */
  def submit(task: => Unit): Unit =
    if onDrainingThread then task
    else { queue.add(() => task); drain() }

  /** [[submit]] `task` and wait for its result (a failure is rethrown here). An interrupt belongs to the thread it was
   *  sent to: when `task` ran on another caller's thread and that thread's interrupt cut it short, it starts again. */
  def run[A](task: => A): A =
    if onDrainingThread then task
    else {
      val caller = Thread.currentThread
      val turn   = new FutureTask[Option[A]](() =>
        try Some(task)
        catch { case _: InterruptedException if Thread.currentThread ne caller => Thread.currentThread.interrupt(); None })
      queue.add(turn)
      drain()
      val answer = try turn.get() catch { case e: ExecutionException => throw e.getCause }
      answer.getOrElse(run(task))
    }

  @scala.annotation.tailrec
  private def runQueued(): Unit = Option(queue.poll()) match {
    case Some(next) => next.run(); runQueued()
    case None       => ()
  }

  /** Runs what is queued unless another thread is at it, then looks again: for a task queued as this one stopped, and for
   *  those behind a submitted task that threw. */
  private def drain(): Unit =
    if !queue.isEmpty && draining.compareAndSet(false, true) then {
      owner.set(Some(Thread.currentThread))
      try runQueued()
      finally { owner.set(None); draining.set(false); drain() }
    }
}
