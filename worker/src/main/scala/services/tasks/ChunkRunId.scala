package services.tasks

/** One chunked scrape run of a cinema (CLAUDE.md, "Typed ids, not strings"): what every chunk and reduce task of the run
 *  carries and is dropped by once the cinema moved on to another run. Stored as its raw string -- the run document's and
 *  every chunk's `runId`, a task payload's `runId` -- converted at those edges. */
final case class ChunkRunId(value: String) extends AnyVal derives CanEqual {
  override def toString: String = value
}
