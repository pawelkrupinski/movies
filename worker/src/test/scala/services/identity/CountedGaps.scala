package services.identity

import services.lookupfill.TmdbIdentityLookups
import scala.util.Try
import services.identity.vocabulary.Answer
import services.identity.vocabulary.toAnswer

/** A replay counting the requests it could not answer in one counter (`misses`): a lookup during
 *  which it grew met a gap. The counter is the replay's, not the lookup's, so lookups take turns. */
final class CountedGaps(misses: () => Long) extends TmdbIdentityLookups.Gaps {
  private val turns = new tools.concurrent.SerialRunner
  def answered[A](read: => A): Answer[A] = turns.run {
    val before = misses()
    Try(read).toOption.filter(_ => misses() == before).toAnswer
  }
}
