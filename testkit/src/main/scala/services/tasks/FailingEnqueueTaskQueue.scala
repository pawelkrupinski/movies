package services.tasks

import java.time.Instant
import java.util.concurrent.atomic.AtomicBoolean

import scala.concurrent.duration.FiniteDuration

import models.TaskType
import tools.contracts.FailsOnPurpose
import models.EnqueueResult

/** A [[TaskQueue]] whose enqueues, while [[failing]], come back [[EnqueueResult.Failed]] — the answer `MongoTaskQueue`
 *  gives a write Mongo could not take — and otherwise land on the in-memory store, so a spec can fail a periodic
 *  enqueuer's writes and then let them through. */
class FailingEnqueueTaskQueue extends InMemoryTaskQueue with FailsOnPurpose {
  val failing = new AtomicBoolean(true)

  override def enqueue(taskType: TaskType, dedupKey: String, payload: Map[String, String], submittedAt: Instant,
                       notBefore: Option[Instant], claimAhead: FiniteDuration): EnqueueResult =
    if failing.get then EnqueueResult.Failed("task queue unwritable")
    else super.enqueue(taskType, dedupKey, payload, submittedAt, notBefore, claimAhead)
}
