package services.tasks

import java.time.Instant
import java.util.UUID
import java.util.concurrent.CopyOnWriteArrayList

import scala.collection.immutable.VectorMap
import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*

import models.TaskType
import models.EnqueueResult

/**
 * In-memory `TaskQueue` for tests and Mongo-less dev. Mirrors
 * [[MongoTaskQueue]]'s semantics: per-dedupKey idempotent enqueue, and the lease
 * cycle — FIFO atomic claim, ownership-guarded complete/release, lease reaping —
 * is [[LeasedTaskQueue]]'s, the same [[TaskLeases]] rules over its own rows. All
 * mutations are one compare-and-set over immutable rows. What a task is written with — its payload and its
 * instants — is written as [[MongoTaskQueue]] inserts it to BSON and read back ([[tools.BsonRoundTrip]]).
 */
open class InMemoryTaskQueue extends LeasedTaskQueue {

  private case class Row(
    id:             String,
    taskType:       TaskType,
    dedupKey:       String,
    payload:        Map[String, String],
    state:          String,
    submittedAt:    Instant,
    attempts:       Int,
    workerId:       Option[WorkerId],
    leaseExpiresAt: Option[Instant],
    nextEligibleAt: Option[Instant] = None,
    enqueuedAt:     Option[Instant] = None,
    lastError:      Option[String]  = None
  ) {
    def matches(matching: TaskRowMatch): Boolean =
      matching.id.forall(_ == id) && matching.state.forall(_ == state) && (matching.states.isEmpty || matching.states.contains(state)) && matching.workerId.forall(workerId.contains) &&
        (matching.taskTypes == TaskTypeScope.All || TaskType.all.contains(taskType)) &&
        matching.eligibleAt.forall(now => !nextEligibleAt.exists(_.isAfter(now))) &&
        matching.leaseExpiredBefore.forall(now => leaseExpiresAt.exists(_.isBefore(now)))

    def changed(change: TaskRowChange): Row = copy(
      state          = change.state,
      workerId       = change.lease.map(_.workerId),
      leaseExpiresAt = change.lease.map(_.expiresAt),
      nextEligibleAt = change.nextEligibleAt.getOrElse(nextEligibleAt),
      attempts       = attempts + change.attemptsBy,
      lastError      = change.lastError.orElse(lastError))
  }

  // Insertion-ordered immutable rows, changed only by `rows.modify` (compare-and-set): no lock, a mutation is atomic.
  private val rows = new tools.concurrent.AtomicState(VectorMap.empty[String, Row])
  private val waitingListeners = new CopyOnWriteArrayList[Option[Instant] => Unit]()

  override def enqueue(
    taskType:    TaskType,
    dedupKey:    String,
    payload:     Map[String, String],
    submittedAt: Instant,
    notBefore:   Option[Instant],
    claimAhead:  FiniteDuration
  ): EnqueueResult = {
    val id     = UUID.randomUUID().toString
    val stored = tools.BsonRoundTrip(MongoTaskQueue.inserted(taskType, dedupKey, payload, submittedAt, notBefore, claimAhead))
    def instant(field: String) = stored.get(field).map(at => Instant.ofEpochMilli(at.asDateTime.getValue))
    val row = Row(id, taskType, dedupKey, MongoTaskQueue.payloadOf(stored), TaskState.Waiting,
      instant("submittedAt").getOrElse(submittedAt), 0, None, None, instant("nextEligibleAt"), instant("enqueuedAt"))
    val result = rows.modify { current =>
      // `complete` removes the row, so any row still present with this key is active.
      if current.values.exists(_.dedupKey == dedupKey) then (current, EnqueueResult.Duplicate)
      else (current.updated(id, row), EnqueueResult.Added)
    }
    // Ring only for genuinely new work — a duplicate is a no-op, exactly like MongoTaskQueue's insert-only change-stream signal.
    if result == EnqueueResult.Added then waitingListeners.asScala.foreach(_(notBefore))
    result
  }

  /** Replace the first WAITING row of `dedupKey` by `change` of it; whether there was one. */
  private def changeWaiting(dedupKey: String)(change: Row => Row): Boolean = rows.modify { current =>
    current.values.find(r => r.dedupKey == dedupKey && r.state == TaskState.Waiting) match {
      case Some(r) => (current.updated(r.id, change(r)), true)
      case None    => (current, false)
    }
  }

  override def raise(dedupKey: String, claimFrom: Instant): Boolean = {
    def earlier(at: Instant) = if at.isAfter(claimFrom) then claimFrom else at
    // an eligibility already set later moves to `claimFrom`; none set is eligible already
    changeWaiting(dedupKey)(r => r.copy(submittedAt = earlier(r.submittedAt), nextEligibleAt = r.nextEligibleAt.map(earlier)))
  }

  override def amendWaiting(dedupKey: String, fields: Map[String, String]): Boolean =
    // "Amended" means MATCHED, as Mongo's matched count reports it: a waiting task that
    // already carries `fields` still runs the caller's request.
    fields.nonEmpty && changeWaiting(dedupKey) { r =>
      val stored = tools.BsonRoundTrip(org.mongodb.scala.Document("payload" -> MongoTaskQueue.payloadDocument(r.payload ++ fields)))
      r.copy(payload = MongoTaskQueue.payloadOf(stored))
    }

  // The rows as [[TaskRows]]: the lease cycle's rules are [[TaskLeases]]' ([[LeasedTaskQueue]]), shared with [[MongoTaskQueue]].
  private object rowStore extends TaskRows {
    def claimOldest(matching: TaskRowMatch, change: TaskRowChange): Option[Task] = rows.modify { current =>
      current.values.filter(_.matches(matching)).toSeq.sortBy(_.submittedAt).headOption match {
        case Some(r) =>
          val claimed = r.changed(change)
          (current.updated(r.id, claimed), Some(Task(claimed.id, claimed.taskType, claimed.dedupKey, claimed.payload, claimed.attempts)))
        case None => (current, None)
      }
    }
    def updateOne(matching: TaskRowMatch, change: TaskRowChange): Unit = rows.modify { current =>
      (current.values.find(_.matches(matching)).fold(current)(r => current.updated(r.id, r.changed(change))), ())
    }
    def updateAll(matching: TaskRowMatch, change: TaskRowChange): Int = rows.modify { current =>
      val matched = current.values.filter(_.matches(matching)).toSeq
      (matched.foldLeft(current)((all, r) => all.updated(r.id, r.changed(change))), matched.size)
    }
    def deleteOne(matching: TaskRowMatch): Unit = rows.modify { current =>
      (current.values.find(_.matches(matching)).fold(current)(r => current - r.id), ())
    }
    def countByState(matching: TaskRowMatch): Map[String, Long] =
      rows.get.values.filter(_.matches(matching)).groupBy(_.state).map { case (state, of) => state -> of.size.toLong }
    def oldest(matching: TaskRowMatch, limit: Int): Seq[TaskSummary] =
      rows.get.values.filter(_.matches(matching)).toSeq.sortBy(_.submittedAt).take(limit)
        .map(r => TaskSummary(r.id, r.taskType.name, r.dedupKey, r.state, r.submittedAt,
          r.attempts, r.workerId, r.leaseExpiresAt, r.lastError, r.nextEligibleAt, r.enqueuedAt))
  }

  protected def taskRows: TaskRows = rowStore

  override def waitingCount(taskType: TaskType): Int =
    rows.get.values.count(r => r.state == TaskState.Waiting && r.taskType == taskType)

  /** Push parity with [[MongoTaskQueue]] for Mongo-less dev/tests: fire
   *  `onWaiting` whenever a fresh task is actually added (see `enqueue`). */
  override def watchWaiting(onWaiting: Option[Instant] => Unit): Option[AutoCloseable] = {
    waitingListeners.add(onWaiting)
    Some(new AutoCloseable { override def close(): Unit = { waitingListeners.remove(onWaiting); () } })
  }
}
