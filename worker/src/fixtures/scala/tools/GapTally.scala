package tools

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.{AtomicLong, LongAdder}

/**
 * The gaps a recording's leaf has met, in all and per reading thread. A lookup reads on one thread and tells its own
 * gap from a neighbour's, read side by side, by whether THAT thread's count moved while it read ([[mine]] before and
 * after): the count of a thread is a value in a map keyed by the thread, never a `ThreadLocal`.
 */
final class GapTally {
  private val all      = new AtomicLong()
  private val byThread = new ConcurrentHashMap[Long, LongAdder]()

  /** One gap met, by the calling thread. */
  def met(): Unit = {
    all.incrementAndGet()
    byThread.computeIfAbsent(Thread.currentThread().threadId(), _ => new LongAdder()).increment()
  }

  /** Every gap met, on any thread. */
  def total: Long = all.get()

  /** The gaps met on the calling thread. */
  def mine: Long = Option(byThread.get(Thread.currentThread().threadId())).fold(0L)(_.sum())
}
