package models

sealed trait EnqueueResult derives CanEqual
object EnqueueResult {
  /** A new waiting task was created. */
  case object Added extends EnqueueResult
  /** An active (waiting or worked-on) task with the same dedupKey already
   *  existed, so nothing was added. */
  case object Duplicate extends EnqueueResult
  /** The queue could not answer — the write itself failed (a Mongo error, not a
   *  duplicate key), so whether the task exists is UNKNOWN and nothing should be
   *  remembered about it. Kept apart from [[Duplicate]] because the two used to be
   *  one: a Mongo error came back as "already queued", the caller dropped the task
   *  believing it in hand, and nothing ever ran it. */
  case class Failed(reason: String) extends EnqueueResult
}

/** What a run's enqueues came to: how many tasks were [[EnqueueResult.Added]], and how many enqueues the queue could
 *  not answer ([[EnqueueResult.Failed]]). A periodic enqueuer any of whose enqueues failed did not do its work: as a
 *  tick's run it is [[tools.TickRun.Incomplete]] ([[run]]), so its stale alert fires while the queue keeps failing. */
final case class Enqueued(added: Int, failed: Int) {
  def +(that: Enqueued): Enqueued = Enqueued(added + that.added, failed + that.failed)
  def run: tools.TickRun = tools.TickRun.completedWhen(failed == 0)

  /** The line saying how many were added (`line` of the count), when any were. */
  def addedNote(line: Int => String): Option[String] = Option.when(added > 0)(line(added))

  /** The line saying how many enqueues failed (`line` of the count), when any did. */
  def failedNote(line: Int => String): Option[String] = Option.when(failed > 0)(line(failed))
}

object Enqueued {
  val Zero: Enqueued = Enqueued(0, 0)

  /** `items` enqueued in turn until `cap` tasks are added or none are left: each asked with the room still under the
   *  cap, so one item adding several cannot overshoot it. What they came to. */
  def upTo[A](cap: Int, items: Iterator[A])(enqueue: (A, Int) => Enqueued): Enqueued = {
    @scala.annotation.tailrec
    def from(enqueued: Enqueued): Enqueued =
      if items.hasNext && enqueued.added < cap then from(enqueued + enqueue(items.next(), cap - enqueued.added)) else enqueued
    from(Zero)
  }

  def of(result: EnqueueResult): Enqueued = result match {
    case EnqueueResult.Added     => Enqueued(1, 0)
    case EnqueueResult.Duplicate => Zero
    case EnqueueResult.Failed(_) => Enqueued(0, 1)
  }
}
