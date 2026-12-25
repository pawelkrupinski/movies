package services.tasks

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.{CinemaMovieJson, ListingStructure}

import java.time.Instant

/** The pure reduction of a run's stored chunks: what is missing and what read incompletely decide `whole`. */
class ReducedRunSpec extends AnyFlatSpec with Matchers {
  private val scraper = new FakeChunkedScraper(Map("a" -> Nil, "b" -> Nil))
  private val run     = ChunkRun("multikino", ChunkRunId("r1"), Seq("a", "b"), Instant.parse("2026-12-08T10:00:00Z"))
  private val emptySlice   = CinemaMovieJson.encode(Nil)

  "ReducedRun.from" should "be whole when every expected chunk is stored complete" in {
    val reduced = ReducedRun.from(Map("a" -> StoredChunk(emptySlice, complete = true), "b" -> StoredChunk(emptySlice, complete = true)), run, scraper)
    (reduced.storedChunks, reduced.expectedChunks, reduced.missingChunks, reduced.incompleteReads) shouldBe ((2, 2, 0, 0))
    reduced.structure shouldBe ListingStructure.Whole
  }

  it should "count a missing chunk and not be whole" in {
    val reduced = ReducedRun.from(Map("a" -> StoredChunk(emptySlice, complete = true)), run, scraper)
    (reduced.missingChunks, reduced.structure) shouldBe ((1, ListingStructure.Partial))
  }

  it should "count an incomplete chunk and a plan marker as incomplete reads" in {
    val chunks = Map("a" -> StoredChunk(emptySlice, complete = false), "b" -> StoredChunk(emptySlice, complete = true),
      ChunkScrapeKeys.PlanIncomplete -> StoredChunk(emptySlice, complete = false))
    val reduced = ReducedRun.from(chunks, run, scraper)
    (reduced.storedChunks, reduced.incompleteReads, reduced.structure) shouldBe ((2, 2, ListingStructure.Partial))
  }
}
