package tools

/** Runs a store's start-up work (an index build, a hydrate) on its own thread, so constructing
 *  the store never blocks boot on Mongo. The body owns its failure handling (each warns in its own words). */
object OffThreadInit {

  /** Starts `body` beside the caller on a thread called `name-0` ([[tools.concurrent.DetachedTask]]). */
  def start(name: String)(body: => Unit): Unit = tools.concurrent.DetachedTask.run(name)(() => body)
}
