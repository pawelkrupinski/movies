package services.tasks

/** The task worker holding a task's lease: one per pool thread, `<pod>-<n>` (CLAUDE.md, "Typed ids, not strings"). Stored
 *  as its raw string in a task row's `workerId` field, converted at the queue's Mongo edge. */
final case class WorkerId(value: String) extends AnyVal derives CanEqual {
  override def toString: String = value

  /** The id of this process's `n`th worker thread: `<this>-<n>`. */
  def thread(n: Int): WorkerId = WorkerId(s"$value-$n")
}
