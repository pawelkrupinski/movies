package services.tasks

import java.util.concurrent.atomic.AtomicBoolean
import tools.contracts.FailsOnPurpose

/** A [[ChunkScrapeStore]] whose READS throw while [[failingReads]] is set — the run marker,
 *  the stored keys, the chunk slices, the run list — and whose writes always land, so a
 *  spec can store a run's chunks and then blind only the reduce that reads them back. */
class FailingReadChunkScrapeStore extends InMemoryChunkScrapeStore with FailsOnPurpose {
  val failingReads = new AtomicBoolean(false)
  private def unreadable() = throw new RuntimeException("scrape_chunks unreadable")

  override def activeRun(cinema: String): Option[ChunkRun] =
    if failingReads.get then unreadable() else super.activeRun(cinema)
  override def storedKeys(cinema: String, runId: ChunkRunId): Set[String] =
    if failingReads.get then unreadable() else super.storedKeys(cinema, runId)
  override def loadChunks(cinema: String, runId: ChunkRunId): Map[String, StoredChunk] =
    if failingReads.get then unreadable() else super.loadChunks(cinema, runId)
  override def activeRuns(): Seq[ChunkRun] =
    if failingReads.get then unreadable() else super.activeRuns()
}
