package tools.concurrent

import java.util.concurrent.{CompletableFuture, ConcurrentHashMap}

/**
 * One read per key at a time: an ask that finds its key being read waits for that read's answer, AS ANSWERED, instead of
 * making its own. A read that threw completes the waiters with `ifThrown` (the caller's "unknown"), and the throw
 * goes to the asker that made the read. With `keepAnswers` the answer stays for every later ask of the key (a round made
 * for one use, that owes one read per key); without it the key is free again once its read ends.
 */
final class KeyedFlight[K, V](ifThrown: V, keepAnswers: Boolean) {
  private val flights = new ConcurrentHashMap[K, CompletableFuture[V]]()

  def once(key: K)(read: => V): V = {
    val mine    = new CompletableFuture[V]()
    val running = flights.putIfAbsent(key, mine)
    if (running ne null) running.join()
    else try { val answer = read; mine.complete(answer); answer }
    finally { mine.complete(ifThrown); if (!keepAnswers) flights.remove(key, mine) }
  }
}
