package services.tasks

/** One chunked scrape run of a cinema (CLAUDE.md, "Typed ids, not strings"): what every chunk and reduce task of the run
 *  carries and is dropped by once the cinema moved on to another run. An opaque String: the run document's and every
 *  chunk's `runId`, and a task payload's, hold it unchanged. */
opaque type ChunkRunId = String

object ChunkRunId {
  def apply(value: String): ChunkRunId = value
  extension (id: ChunkRunId) def value: String = id
  given CanEqual[ChunkRunId, ChunkRunId] = CanEqual.derived
}
