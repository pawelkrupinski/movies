package controllers

import java.util.concurrent.ConcurrentLinkedQueue

import scala.concurrent.ExecutionContext

/** An `ExecutionContext` that runs nothing until told to: submitted tasks queue up
 *  and [[runAll]] executes them on the calling thread. Lets a spec observe the
 *  moment BETWEEN "a background render was scheduled" and "it finished" — the
 *  window stale-while-revalidate exists to serve from — deterministically, with
 *  no thread and no sleep. */
final class ManualExecutionContext extends ExecutionContext {
  private val queued = new ConcurrentLinkedQueue[Runnable]

  override def execute(runnable: Runnable): Unit = { queued.add(runnable); () }
  override def reportFailure(cause: Throwable): Unit = throw cause

  /** How many tasks are waiting to run. */
  def pending: Int = queued.size

  /** Run every queued task, including any a task queues while running. */
  def runAll(): Unit = Iterator.continually(queued.poll()).takeWhile(_ != null).foreach(_.run())
}
