package services.tasks

import java.time.Instant

import scala.util.Try

import play.api.Logging
import models.TaskType
import models.Enqueued

/** The queue side of a [[ScrapeReaper]] tick: how much scrape work is already waiting, and the
 *  enqueue of the venues admitted. */
final class ScrapeEnqueuer(queue: TaskProducer, admission: ScrapeAdmission) extends Logging {

  /** Outstanding work in TASKS. A waiting ScrapeCinema is counted as the fan-out it is
   *  about to become, not the one task it currently is: on a chunked country the
   *  planner is an INTENTION to enqueue ~36 more, and a budget that ignores that keeps
   *  admitting against room it has already committed. Prod showed exactly that shape —
   *  ScrapeCinema=13 waiting with ScrapeChunk=0, ~470 tasks of pending fan-out read as 13.
   *  A backlog that cannot be READ is not an empty backlog: `waitingCount` throws on a
   *  failed read (it used to answer 0 — the reading of an empty queue, so a Mongo blip
   *  was the one moment the whole budget got admitted on top of an unknown pile), and so
   *  this fails.
   *
   *  Every task type a cinema scrape can be sitting in is counted: `ScrapeCinema` alone is NOT the
   *  scrape's cost. Counting only the planner makes the bound blind to two orders of magnitude of the
   *  work it has just created: the reaper sees a near-empty ScrapeCinema queue, judges itself under
   *  budget, and keeps enqueueing — so the pool never reaches the idle gap the bound exists to buy.
   *  Measured on kinowo-worker-uk 2026-07-28, when a credit-throttle back-off used the same count:
   *  381-1142 tasks waiting against a cap of 26, with the pool pinned busy all day. PL, whose venues
   *  mostly don't chunk, held 5-55 and recovered between ticks exactly as designed. */
  def outstanding(): Try[Int] = Try(
    queue.waitingCount(TaskType.ScrapeChunk) +
    queue.waitingCount(TaskType.ScrapeChunkReduce) +
    queue.waitingCount(TaskType.ScrapeCinema) * admission.typicalVenueCost
  )

  /** Enqueue due cinemas in order until `cap` NEW tasks have been added or the next
   *  doesn't fit `room`; already-waiting/working cinemas dedup for free (they count
   *  against neither), each submitted at `now`, the tick's one instant. Returns how many tasks were actually added, and
   *  how many enqueues failed. */
  def enqueueUpTo(due: Vector[(String, String)], cap: Int, room: ScrapeAdmission.Room, now: Instant): Enqueued = {
    var enqueued = Enqueued.Zero
    var spent    = 0.0
    due.iterator.takeWhile { case (key, _) => ScrapeEnqueuer.admits(enqueued, spent, cap, room, key) }
      .foreach { case (key, displayName) =>
        val result = queue.enqueued(TaskType.ScrapeCinema, key, Map(ScrapeCinemaWork.CinemaKey -> displayName), submittedAt = now)
        spent = ScrapeEnqueuer.spentAfter(spent, result, admission.costOf(key))
        enqueued += result
      }
    enqueued.failedNote(n => s"ScrapeReaper: $n scrape enqueue(s) failed; they stay due for the next tick.").foreach(note => logger.warn(note))
    enqueued
  }
}

object ScrapeEnqueuer {
  /** Whether the venue `key` is still enqueued: under `cap` tasks added, and it fits what `spent` leaves of `room`
   *  (the first task added is always admitted). */
  def admits(enqueued: Enqueued, spent: Double, cap: Int, room: ScrapeAdmission.Room, key: String): Boolean =
    enqueued.added < cap && room.fits(spent, key, if enqueued.added == 0 then AdmissionTurn.First else AdmissionTurn.Later)

  /** The budget spent once `result` is in: a venue that added a task costs `cost`, a deduplicated or failed one nothing. */
  def spentAfter(spent: Double, result: Enqueued, cost: Double): Double =
    if result.added > 0 then spent + cost else spent
}
