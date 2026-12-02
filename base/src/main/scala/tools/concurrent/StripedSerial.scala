package tools.concurrent

/** A single-writer queue per key, striped over [[StripedSerial.Stripes]] [[SerialRunner]]s: work on one key runs one task
 *  at a time in submission order, work on different keys proceeds side by side (bar a stripe they happen to share).
 *  No lock is held while a task runs, so a task may do IO; a fixed array keeps the memory bounded however many keys come.
 *  Reentrant per stripe, as [[SerialRunner]] is. */
final class StripedSerial(stripes: Int = StripedSerial.Stripes) {
  private val runners = Array.fill(stripes)(new SerialRunner)

  /** `task` after every task queued before it on `key`'s stripe; its result, or its failure, comes back here. */
  def run[A](key: String)(task: => A): A = runners(Math.floorMod(key.hashCode, stripes)).run(task)
}

object StripedSerial {
  /** Enough that the threads a scrape walk runs on rarely meet on one stripe. */
  val Stripes = 1024
}
