package tools

import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.{ExecutionContext, Future}

/**
 * An executor that gives every task a thread of its own, for a test whose work must start the
 * moment it is submitted because the spec then waits a bounded time for it.
 *
 * Not `ExecutionContext.global`: other suites in the same test JVM keep that pool busy (a few-core
 * CI runner has only a few threads in it), so work queued there can start after a spec's wait has
 * already run out — the spec then times the pool's queue, not the code. `NoGlobalPoolInTestsSpec`
 * keeps `global` out of test sources.
 */
object DedicatedThreads extends ExecutionContext {
  private val created = new AtomicInteger(0)

  def execute(task: Runnable): Unit = {
    unstarted(task).start()
  }

  /** A daemon thread for `body`, not yet started: the case races or blocks this thread against the test's own and needs the
   *  handle (join, state, interrupt). `name` shows in a thread dump. The one place a test makes a raw thread. */
  def unstarted(name: String, body: Runnable): Thread = Thread.ofPlatform().daemon().name(name).unstarted(body)

  def unstarted(body: Runnable): Thread = unstarted(s"dedicated-test-thread-${created.incrementAndGet()}", body)

  /** [[unstarted]], started. */
  def started(body: Runnable): Thread = { val thread = unstarted(body); thread.start(); thread }

  def reportFailure(cause: Throwable): Unit = cause.printStackTrace()

  /** `body` on a thread of its own, as a Future. */
  def future[A](body: => A): Future[A] = Future(body)(using this)
}
