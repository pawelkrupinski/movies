package services.tasks

/** The task worker holding a task's lease: one per pool thread, `<pod>-<n>` (CLAUDE.md, "Typed ids, not strings"). An opaque
 *  String: a task row's `workerId` field holds it unchanged. */
opaque type WorkerId = String

object WorkerId {
  def apply(value: String): WorkerId = value
  extension (id: WorkerId) {
    def value: String = id
    /** The id of this process's `n`th worker thread: `<this>-<n>`. */
    def thread(n: Int): WorkerId = s"$id-$n"
  }
  given CanEqual[WorkerId, WorkerId] = CanEqual.derived
}
