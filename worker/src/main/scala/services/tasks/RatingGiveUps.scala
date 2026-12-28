package services.tasks

import java.util.concurrent.ConcurrentHashMap

/**
 * The rating questions the queue GAVE UP on — dropped past their attempts or as a failure a retry would replay
 * ([[TaskSettlement]]) — each with the payload it was asked with, so the [[RatingEnqueuer]] does not ask the same
 * question again (the resolver rules' R3: an exhausted question is re-asked only when a fact in it changes).
 *
 * A drop leaves no freshness stamp (a stamp says a rating RAN, and the never-run census, `RatingFetchNeverRuns`, must
 * keep seeing a film that never got one), so the reaper judged the key due again on its very next tick and asked it
 * afresh: two Akademia Polskiego Filmu event titles, each answered HTTP 400 by Filmweb's search, went through their 12
 * attempts and straight back onto the queue about 500 times each over 2026-11-23..12-06.
 *
 * Re-asked when: the payload (the row's title and year) differs from the one given up on; a forced re-enrich (a
 * re-resolve, [[forget]]); the key completes some other way (a retrigger's task answered, [[answered]]); or the
 * worker restarts — this is the worker's memory, not a stored verdict, so a transient outage that exhausted a key
 * costs it at most until the next deploy.
 */
final class RatingGiveUps {
  // dedup key -> the payload the dropped task carried
  private val givenUp = new ConcurrentHashMap[String, Map[String, String]]()

  /** `task` was dropped without an answer: remembered when it is a rating question. */
  def dropped(task: Task): Unit =
    if RatingGiveUps.isRating(task) then { givenUp.put(task.dedupKey, task.payload); () }

  /** `task` completed (done or skipped as fresh): any give-up on its key is over. */
  def answered(task: Task): Unit = forget(task.dedupKey)

  /** Every give-up now: dedup key -> the payload it was given up with. */
  def snapshot: Map[String, Map[String, String]] = {
    import scala.jdk.CollectionConverters.*
    givenUp.asScala.toMap
  }

  def forget(dedupKey: String): Unit = { givenUp.remove(dedupKey); () }
}

object RatingGiveUps {
  private val ratingTypes = RatingSources.all.map(_.taskType).toSet

  def isRating(task: Task): Boolean = ratingTypes.contains(task.taskType)
}
