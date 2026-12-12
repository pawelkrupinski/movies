package services.tasks


import models.EnqueueResult
import java.time.Instant

import scala.concurrent.duration.FiniteDuration

import models.TaskType

/**
 * A [[TaskQueue]] decorator that meters every enqueue onto a
 * [[TaskPipelineBinder]]. `enqueue` is the one place all of a worker's deferred
 * work enters the system (every reaper/enqueuer calls it on the shared queue),
 * so wrapping it once at the composition root captures the full inflow — both
 * the tasks actually added and the ones collapsed onto an active duplicate —
 * without threading the metrics object through every caller.
 *
 * The claim/finish side is metered separately, by the same [[TaskPipelineBinder]] acting
 * as the worker's `TaskObserver`, because only the worker knows the handler
 * outcome (done vs skipped vs reschedule) that a queue-level decorator can't see.
 * Every other method is [[ForwardingTaskQueue]]'s straight pass-through.
 */
class MeteredTaskQueue(delegate: TaskQueue, metrics: TaskPipelineBinder) extends ForwardingTaskQueue(delegate) {

  override def enqueue(taskType: TaskType, dedupKey: String, payload: Map[String, String], submittedAt: Instant, notBefore: Option[Instant], claimAhead: FiniteDuration): EnqueueResult = {
    val result = delegate.enqueue(taskType, dedupKey, payload, submittedAt, notBefore, claimAhead)
    metrics.recordEnqueue(taskType, MeteredTaskQueue.labelOf(result))
    result
  }
}

object MeteredTaskQueue {
  /** The `result` label an enqueue's answer is counted under. */
  def labelOf(result: EnqueueResult): String = result match {
    case EnqueueResult.Added     => WorkerTaskMetrics.EnqueueResult.Added
    case EnqueueResult.Duplicate => WorkerTaskMetrics.EnqueueResult.Deduped
    case EnqueueResult.Failed(_) => WorkerTaskMetrics.EnqueueResult.Failed
  }
}
