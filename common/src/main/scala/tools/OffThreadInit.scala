package tools

/** Runs a store's start-up work (an index build, a hydrate) on its own thread, so constructing
 *  the store never blocks boot on Mongo. The body owns its failure handling (each warns in its own words). */
object OffThreadInit {

  /** Starts `body` once, beside the caller, on a virtual thread named `name-0` (what a thread dump shows). The
   *  executor is [[DaemonExecutors]]' one-thread-per-task pool, made for this one task and shut at once: that lets the
   *  body finish and then releases the executor, so nothing is left to stop. It is never awaited: waiting would put the
   *  start-up work back on the caller's (the boot's) time, which is what this exists to avoid. */
  def start(name: String)(body: => Unit): Unit = {
    val executor = DaemonExecutors.virtualThreadExecutor(name)
    executor.execute(() => body)
    executor.shutdown()
  }
}
