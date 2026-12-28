package services.tasks

import java.time.{Clock, Instant}

import scala.util.{Failure, Success, Try}

import play.api.Logging
import services.tasks.WorkerTaskMetrics.Outcome
import tools.Stopwatch

/**
 * What a task the pool ran comes to on the queue, from what its handler answered: completed (Done,
 * Skipped, a deterministic failure, or past `maxAttempts`), or released back to waiting — held on the
 * per-task exponential backoff after a failure, until the handler's own instant (capped) after a
 * `Deferred`, at once with its attempt given back when the worker is stopping. Every outcome is told to
 * the observer.
 *
 * @param onCompleted invoked with the task the instant it completes successfully (Done/Skipped), never on a
 *                    reschedule. The composition root wires this to publish a `TaskFinished` event so consumers
 *                    (e.g. the chunk-scrape coordinator) can chain follow-up work.
 * @param onDropped   invoked with a task completed WITHOUT success — exhausted, or failed permanently — so the work's
 *                    own reaper can tell a question it gave up on from one never asked ([[RatingGiveUps]]).
 */
final class TaskSettlement(
  queue:       TaskConsumer,
  observer:    TaskObserver = TaskObserver.NoOp,
  maxAttempts: TaskWorker.MaxAttempts = TaskWorker.MaxAttempts(TaskWorker.DefaultMaxAttempts),
  onCompleted: Task => Unit = _ => (),
  onDropped:   Task => Unit = _ => (),
  clock:       Clock
) extends Logging {
  import TaskWorker.PollResult

  /** Settle `task`, which `workerId` ran to `handled` (its outcome and how long it took; none when no handler is wired
   *  here, [[TaskSettlement.noHandler]]); `pool` says whether it is shutting down. The clock is read once, for either. */
  def settle(task: Task, workerId: WorkerId, handled: Option[Stopwatch.Timed[Try[HandlerOutcome]]], pool: PoolState): PollResult =
    carryOut(task, workerId, TaskSettlement.decided(task, handled.map(_.value), pool, maxAttempts, clock.instant()), handled.fold(0L)(_.millis))

  /** A task its worker stopped holding: back to waiting, claimable at once, the attempt `claim` charged given back. */
  def handBack(task: Task, workerId: WorkerId, handleMillis: Long): PollResult =
    carryOut(task, workerId, TaskSettlement.HandedBack, handleMillis)

  /** Carry `settled` out on the queue, then tell the observer. */
  private def carryOut(task: Task, workerId: WorkerId, settled: TaskSettlement.Settled, handleMillis: Long): PollResult = {
    settled.warnings.foreach(logger.warn(_))
    settled.errors.foreach(logger.error(_))
    val result = settled match {
      case completion: TaskSettlement.Settled.Complete => completed(task, workerId, completion)
      case release: TaskSettlement.Settled.Release     => released(task, workerId, release)
    }
    observer.onFinished(task, settled.outcome, handleMillis)
    result
  }

  /** Off the queue; a success fires the chain hook, a drop the drop hook (a buggy one must not fail the completed task). */
  private def completed(task: Task, workerId: WorkerId, completion: TaskSettlement.Settled.Complete): PollResult = {
    queue.complete(task.id, workerId)
    val (hook, name) = if completion.chained then (onCompleted, "chain") else (onDropped, "drop")
    Try(hook(task)).failed.foreach(e => logger.error(s"Task ${task.dedupKey} completed, but its $name hook failed: ${tools.FailureText.of(e)}", e))
    PollResult.Completed
  }

  private def released(task: Task, workerId: WorkerId, release: TaskSettlement.Settled.Release): PollResult = {
    queue.release(task.id, workerId, release.error, release.notBefore, release.refundAttempt)
    PollResult.Returned
  }
}

/** Whether the worker pool a task ran on is shutting down. */
enum PoolState derives CanEqual {
  case Running, Stopping
}

object TaskSettlement {
  import HandlerOutcome.*

  /** What a task comes to: [[decide]] on what its handler did, or [[noHandler]] when none is wired here (`handled` none). */
  def decided(task: Task, handled: Option[Try[HandlerOutcome]], pool: PoolState, maxAttempts: TaskWorker.MaxAttempts, now: Instant): Settled =
    handled.fold[Settled](noHandler(task, now))(decide(task, _, pool, maxAttempts, now))

  /** No handler wired here (e.g. mid-deploy) — return it, held off for `NoHandlerBackoff`, so a node
   *  that has the handler can take it rather than tombstoning unfinished work. Never claimable at
   *  once: as the oldest waiting row it would be every claim's next, and starve the queue. */
  def noHandler(task: Task, now: Instant): Settled.Release =
    Settled.Release(Some(s"no handler for ${task.taskType.name}"), Some(now.plusMillis(TaskWorker.NoHandlerBackoff.toMillis)),
      refundAttempt = AttemptRefund.Refund, Outcome.NoHandler)

  /** What a task comes to on the queue: completed, or released back to waiting; `outcome` is the observer's, `warnings`
   *  the lines logged for it at WARN (a failed attempt with a retry scheduled) and `errors` those logged at ERROR (the
   *  task dropped: exhausted or permanently failed). */
  enum Settled {
    /** Off the queue; `chained`: a success, which fires the chain hook — otherwise a drop (exhausted or permanent). */
    case Complete(outcome: String, chained: Boolean, warnings: Seq[String] = Nil, errors: Seq[String] = Nil)
    /** Back to waiting, claimable from `notBefore` (at once when none); `refundAttempt` gives back the attempt `claim`
     *  charged. */
    case Release(error: Option[String], notBefore: Option[Instant], refundAttempt: AttemptRefund, outcome: String,
                 warnings: Seq[String] = Nil, errors: Seq[String] = Nil)

    def outcome: String
    def warnings: Seq[String]
    def errors: Seq[String]
  }

  /** Back to waiting at once, the attempt given back: a task its worker stopped holding. */
  val HandedBack: Settled = Settled.Release(Some("the worker stopped"), notBefore = None, refundAttempt = AttemptRefund.Refund, Outcome.Deferred)

  /** What `task` comes to from what its handler answered, at `now`; `pool` says whether it is shutting down. */
  def decide(task: Task, outcome: Try[HandlerOutcome], pool: PoolState, maxAttempts: TaskWorker.MaxAttempts, now: Instant): Settled =
    outcome match {
      case Success(Done)    => Settled.Complete(Outcome.Done, chained = true)
      case Success(Skipped) => Settled.Complete(Outcome.Skipped, chained = true)
      // Stopping: whatever the handler made of the interrupt is the shutdown's, not the task's — handed back at
      // once, its attempt given back, for the next pod to claim without waiting out a lease or a backoff.
      case _ if pool == PoolState.Stopping => HandedBack
      case Success(Reschedule(err)) => retry(task, err, Outcome.Rescheduled, maxAttempts, now, warnings = Nil)
      // No work was attempted, so no backoff is owed and no attempt is charged:
      // hold the task until the precondition is due to clear (the handler knows
      // when — e.g. the circuit's own half-open instant) and hand back the
      // increment `claim` took. Falls back to the normal curve when the handler
      // names no instant, so an unhinted defer still can't hot-loop — and never past MaxBackoff.
      case Success(Deferred(err, notBefore)) =>
        Settled.Release(err, Some(notBefore.fold(backoffUntil(task.attempts, now))(capped(_, now))), refundAttempt = AttemptRefund.Refund,
          Outcome.Deferred)
      case Failure(exception) => failed(task, exception, maxAttempts, now)
    }

  /** A handler that threw `exception`: deferred when its host turned it back unsent, dropped when a retry would replay
   *  it, else retried on the backoff. */
  private def failed(task: Task, exception: Throwable, maxAttempts: TaskWorker.MaxAttempts, now: Instant): Settled =
    exception match {
      // The task's host turned it back unsent -- its breaker open, or a pause (the 429 gate, a pace) past what the
      // caller waits for (`tools.HostWait`): deferred as `Deferred` is, to when the host takes requests again, its
      // attempt given back. Nothing was attempted, so nothing is owed a backoff.
      case HostDownDeferrals.HostDown(open) =>
        Settled.Release(Some(open.getMessage), Some(capped(now.plusMillis(open.openForMs), now)), refundAttempt = AttemptRefund.Refund,
          Outcome.Deferred)
      case _ if TaskWorker.isDeterministic(exception) =>
        Settled.Complete(Outcome.Permanent, chained = false, errors =
          Seq(s"Task ${task.taskType.name}/${task.dedupKey} failed permanently on attempt ${task.attempts} — " +
               s"dropping it without retry, a retry would replay it: ${exception.getMessage}"))
      case _ =>
        retry(task, Some(tools.FailureText.of(exception)), Outcome.Failed, maxAttempts, now,
          warnings = Seq(s"Task ${task.taskType.name}/${task.dedupKey} failed: ${exception.getMessage}"))
    }

  /** A failed attempt: back to waiting on its backoff, or — past `maxAttempts` — exhausted.
   *
   *  EXHAUSTED is the terminal state of a task that never succeeded: past `maxAttempts` it is
   *  DROPPED — removed from the queue without success — logged once with its last
   *  error, and metered as `exhausted`. Before this a failing task rode the 30-minute
   *  backoff for the life of the deployment. The queue keeps no tombstone (an active
   *  dedup entry that never cleared would block the key for ever, turning a transient
   *  outage into a permanent hole), so the reapers remain the retry-forever loop, at
   *  their own cadence: one that still finds the work due re-enqueues it fresh. A
   *  `Deferred` never reaches here — it refunds its attempt, so a circuit-open host
   *  cannot exhaust a task it never let run. Not chained: the chain hook fires on success only. */
  private def retry(task: Task, error: Option[String], outcome: String, maxAttempts: TaskWorker.MaxAttempts, now: Instant,
                    warnings: Seq[String]): Settled =
    if task.attempts >= maxAttempts.value then {
      val dropped = s"Task ${task.taskType.name}/${task.dedupKey} exhausted ${task.attempts} attempts — dropping it (last error: ${error.getOrElse("none")})."
      Settled.Complete(Outcome.Exhausted, chained = false, warnings, errors = Seq(dropped))
    }
    else Settled.Release(error, Some(backoffUntil(task.attempts, now)), refundAttempt = AttemptRefund.Keep, outcome, warnings)

  // When this attempt failed transiently, hold the task back from re-claim until
  // its exponential backoff elapses (see `TaskWorker.retryBackoffFor`).
  private def backoffUntil(attempts: Int, now: Instant): Instant =
    now.plusMillis(TaskWorker.retryBackoffFor(attempts).toMillis)

  // A handler's own "not before" is a hint, not a lease on the queue: held to the backoff cap
  // so a precondition that names a far-off instant (or a bug that does) cannot park its task
  // past the point the pool would have retried a genuine failure.
  private def capped(notBefore: Instant, now: Instant): Instant = {
    val ceiling = now.plusMillis(TaskWorker.MaxBackoff.toMillis)
    if notBefore.isAfter(ceiling) then ceiling else notBefore
  }
}
