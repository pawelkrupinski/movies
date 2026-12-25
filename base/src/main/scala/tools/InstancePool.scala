package tools

import java.util.concurrent.ConcurrentLinkedQueue

/** Instances of something that is not safe to share between threads (an ICU transliterator), each lent to ONE caller at a
 *  time: [[use]] takes an idle one (a new one when none is idle), runs the work with it passed in, and puts it back. A thread
 *  holds no instance between calls, so there is nothing per thread to hide; the pool holds as many instances as were ever in
 *  use at once. `make` runs with no lock held and may run twice for two callers arriving together. */
final class InstancePool[A](make: () => A) {
  private val idle = new ConcurrentLinkedQueue[A]

  def use[B](work: A => B): B = {
    val instance = Option(idle.poll()).getOrElse(make())
    try work(instance)
    finally { idle.offer(instance): Unit } // an unbounded queue always accepts
  }

  /** Instances waiting for a caller. */
  def idleCount: Int = idle.size
}
