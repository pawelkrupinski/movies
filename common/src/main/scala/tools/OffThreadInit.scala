package tools

import java.util.concurrent.Executors

/** Runs a store's start-up work (an index build, a hydrate) on its own thread, so constructing
 *  the store never blocks boot on Mongo. The body owns its failure handling (each warns in its own words). */
object OffThreadInit {

  /** Starts `body` once, beside the caller, on a virtual thread named `name-0` (what a thread dump shows). The executor
   *  made for it is shut down at once, which lets the body finish and then releases the executor: nothing is left to stop. */
  def start(name: String)(body: => Unit): Unit = {
    val executor = Executors.newVirtualThreadPerTaskExecutor()
    executor.execute { () =>
      Thread.currentThread().setName(s"$name-0")
      body
    }
    executor.shutdown()
  }
}
