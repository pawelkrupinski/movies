package tools.concurrent

import java.util.concurrent.Executors

/** Runs one task beside the caller, for work too slow to wait for (a store's index build, a harness's read) that has no
 *  pool of its own. Infrastructure like the other helpers here: handing work to an executor is no effect of its caller. */
object DetachedTask {

  /** Runs `task` once on a virtual thread named `name-0` (what a thread dump shows). The executor made for it is shut
   *  down at once, which lets the task finish and then releases the executor, so there is nothing left to stop. The
   *  task owns its failures. */
  def run(name: String)(task: Runnable): Unit = {
    val executor = Executors.newThreadPerTaskExecutor(Thread.ofVirtual().name(s"$name-", 0L).factory())
    executor.execute(task)
    executor.shutdown()
  }
}
