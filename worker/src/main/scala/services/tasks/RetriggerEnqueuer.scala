package services.tasks

import java.time.Clock

import models.CacheKey
import services.freshness.FreshnessStore
import services.tasktypes.TaskType

/**
 * Puts one retriggered task on the queue. A rating task's dedup and freshness are keyed on the stable tmdbId, so the
 * periodic reaper would otherwise skip a re-enqueue as still-fresh (the stamp predates the merge): the stamp is
 * INVALIDATED first, so the handler's freshness re-gate sees the work as due and actually re-fetches with the merge's
 * corrected inputs. The IMDb-id resolve isn't freshness-gated (the queue's per-dedupKey idempotency is its guard), so it
 * is a plain enqueue.
 */
final class RetriggerEnqueuer(queue: TaskProducer, freshness: FreshnessStore,
                              // Stamps each retriggered task's `submittedAt`.
                              clock: Clock) {

  /** Enqueue `task` for the row at `key` (its TMDB id `tmdbId`); the IMDb-id resolve searches `searchTitle`. */
  def enqueue(task: RetriggerTask, key: CacheKey, tmdbId: Option[Int], searchTitle: => String): Unit = {
    val job = RetriggerEnqueuer.jobOf(task, key, tmdbId, searchTitle)
    job.staleStamp.foreach(freshness.invalidate)
    queue.enqueue(job.taskType, job.dedup, job.payload, submittedAt = clock.instant())
    ()
  }
}

object RetriggerEnqueuer {
  /** The task a retrigger puts on the queue, and the freshness stamp it clears first (a rating's, keyed on its dedup). */
  final case class Job(taskType: TaskType, dedup: String, payload: Map[String, String], staleStamp: Option[String])

  /** PURE: `task`'s job for the row at `key`; only the IMDb-id resolve reads `searchTitle`. */
  def jobOf(task: RetriggerTask, key: CacheKey, tmdbId: Option[Int], searchTitle: => String): Job = task match {
    case RetriggerTask.Rating(taskType, kind) =>
      val dedup = RatingTasks.dedupKey(kind, key, tmdbId)
      Job(taskType, dedup, RatingTasks.payload(key), staleStamp = Some(dedup))
    case RetriggerTask.ResolveImdbId =>
      Job(TaskType.ResolveImdbId, EnrichTaskKeys.resolveImdbIdDedup(key.cleanTitle, key.year),
        EnrichTaskKeys.resolveImdbIdPayload(key.cleanTitle, key.year, searchTitle), staleStamp = None)
  }
}
