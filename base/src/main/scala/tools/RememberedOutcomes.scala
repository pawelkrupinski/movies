package tools

import java.util.concurrent.{CompletableFuture, ConcurrentHashMap}

import scala.util.Try

/**
 * One outcome per key, kept for this object's life: the first ask of a key makes it, and every other ask, at once or
 * later, is given the same value or the same failure. The first ask runs OUTSIDE the map (inside `computeIfAbsent` it
 * would hold the bin for a whole request, so other keys hashing to it waited).
 *
 * An ask cut short (an interrupt, a fatal error: what `Try` lets through) says nothing of its key: the throw goes to
 * the asker it happened to, the key is forgotten, and an ask that waited on it makes its own. Remembered, one probe's
 * interrupt was thrown at every later asker of its page (Record scrape fixtures #248).
 */
final class RememberedOutcomes[K, V] {
  private val outcomes = new ConcurrentHashMap[K, CompletableFuture[Option[Try[V]]]]()

  def once(key: K)(ask: => V): V = {
    val mine = new CompletableFuture[Option[Try[V]]]
    Option(outcomes.putIfAbsent(key, mine)).fold(asked(key, mine)(ask))(first => first.join().fold(once(key)(ask))(replayed))
  }

  private def asked(key: K, mine: CompletableFuture[Option[Try[V]]])(ask: => V): V =
    try {
      val outcome = Try(ask)
      mine.complete(Some(outcome))
      replayed(outcome)
    } finally if !mine.isDone then {
      outcomes.remove(key, mine)   // before its waiters wake: they ask afresh
      mine.complete(None)
      ()
    }

  private def replayed(outcome: Try[V]): V = outcome.fold(thrown => throw thrown, identity)
}
