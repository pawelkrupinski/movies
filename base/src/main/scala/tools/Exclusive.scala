package tools

import java.util.concurrent.locks.ReentrantLock

/** A mutual-exclusion section for a short, IO-free multi-step update of state that no concurrent structure can
 *  hold atomically: `exclusive { ... }` runs the body holding a [[ReentrantLock]], released in `finally`. Never
 *  hold one across IO (a store, HTTP, a sleep) -- hand that to a [[SerialRunner]] or do it outside. */
// Why a lock at all: the callers update TWO structures (or run a callback) that must move together; no single atomic structure holds that.
final class Exclusive {
  private val lock = new ReentrantLock()

  def apply[A](body: => A): A = {
    lock.lock()
    try body finally lock.unlock()
  }
}
