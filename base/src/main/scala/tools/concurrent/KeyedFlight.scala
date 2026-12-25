package tools.concurrent

import java.util.concurrent.{CompletableFuture, ConcurrentHashMap}

/**
 * One read per key at a time: an ask that finds its key being read waits for that read's answer, AS ANSWERED, instead of
 * making its own. A read that threw completes the waiters with `ifThrown` (the caller's "unknown"), and the throw
 * goes to the asker that made the read. [[KeyedFlight.Answers.Kept]]: the answer stays for every later ask of the key (a
 * round made for one use, that owes one read per key); [[KeyedFlight.Answers.Freed]]: the key is free again once its
 * read ends.
 */
final class KeyedFlight[K, V](ifThrown: V, answers: KeyedFlight.Answers) {
  private val flights = new ConcurrentHashMap[K, CompletableFuture[V]]()

  def once(key: K)(read: => V): V = {
    val mine    = new CompletableFuture[V]()
    Option(flights.putIfAbsent(key, mine)) match {
      case Some(running) => running.join()
      case None =>
        try { val answer = read; mine.complete(answer); answer }
        finally {
          mine.complete(ifThrown)
          answers match {
            case KeyedFlight.Answers.Freed => { val _ = flights.remove(key, mine) } // false only when a rival replaced it: nothing to free
            case KeyedFlight.Answers.Kept  => ()
          }
        }
    }
  }
}

object KeyedFlight {
  /** What becomes of a key's answer once its read ends: kept for every later ask, or freed for a fresh read. */
  enum Answers { case Kept, Freed }
}
