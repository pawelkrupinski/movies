package tools

/** A spec's own resource -- a boot, a wiring, a cache, a reaper, a store -- stopped or closed when the test body ends, whether it
 *  returns or throws. Called as `afterwards(boot.stop()) { ...; thePoint { ... } }` it leaves the marker the test's last statement,
 *  which a bare `boot.stop()` after it (or a `try ... finally boot.stop()` around it) would not; for a pool or scheduler,
 *  [[SpecPool.shuttingDown]]. */
object SpecCleanup {
  def afterwards[A](cleanup: => Unit)(body: => A): A =
    try body finally cleanup
}
