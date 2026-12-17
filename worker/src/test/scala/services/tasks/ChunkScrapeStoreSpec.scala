package services.tasks

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant
import scala.concurrent.duration._
import tools.ThePoint.thePoint

class ChunkScrapeStoreSpec extends AnyFlatSpec with Matchers {

  private val now   = Instant.parse("2026-06-25T00:00:00Z")
  private val stale = 15.minutes
  private def store = new InMemoryChunkScrapeStore()

  "startRun" should "start a run when none is active, then refuse a second while it's fresh (the mutex)" in {
    val s  = store
    val r1 = s.startRun("Kino", Seq("a", "b"), now, stale)
    thePoint {
      r1 shouldBe defined
      s.startRun("Kino", Seq("a", "b"), now, stale) shouldBe None
      s.activeRun("Kino").map(_.runId) shouldBe r1
      s.activeRun("Kino").map(_.expectedKeys) shouldBe Some(Seq("a", "b"))
    }
  }

  it should "supersede a STALE active run with a new one" in {
    val s     = store
    val r1    = s.startRun("Kino", Seq("a"), now, stale).get
    val later = now.plusSeconds(16 * 60)
    val r2    = s.startRun("Kino", Seq("a"), later, stale)
    thePoint {
      r2 shouldBe defined
      r2 should not be Some(r1)
      s.activeRun("Kino").map(_.runId) shouldBe r2
    }
  }

  "storeChunk" should "persist per active run, ignoring a stale runId" in {
    val s = store
    val r = s.startRun("Kino", Seq("a", "b"), now, stale).get
    s.storeChunk("Kino", r, "a", StoredChunk("VA"), now)
    s.storeChunk("Kino", ChunkRunId("ghost"), "b", StoredChunk("VB"), now) // not the active run → ignored
    thePoint {
      s.storedKeys("Kino", r) shouldBe Set("a")
      s.loadChunks("Kino", r)  shouldBe Map("a" -> StoredChunk("VA"))
      s.storedKeys("Kino", ChunkRunId("ghost")) shouldBe empty
    }
  }

  // A stalled attempt whose lease expired can land after its retry: its slice must not replace the retry's.
  it should "keep a later attempt's slice from an earlier attempt landing after it" in {
    val s = store
    val r = s.startRun("Kino", Seq("a"), now, stale).get
    s.storeChunk("Kino", r, "a", StoredChunk("whole", attempt = 2), now)
    s.storeChunk("Kino", r, "a", StoredChunk("partial", complete = false, attempt = 1), now)
    s.loadChunks("Kino", r) shouldBe Map("a" -> StoredChunk("whole", attempt = 2))
    s.storeChunk("Kino", r, "a", StoredChunk("newer", complete = false, attempt = 3), now)
    thePoint {
      s.loadChunks("Kino", r) shouldBe Map("a" -> StoredChunk("newer", complete = false, attempt = 3))
    }
  }

  "completeRun" should "drop the run and its chunks only for the matching runId" in {
    val s = store
    val r = s.startRun("Kino", Seq("a"), now, stale).get
    s.storeChunk("Kino", r, "a", StoredChunk("VA"), now)
    s.completeRun("Kino", ChunkRunId("not-this-run"))
    s.activeRun("Kino") shouldBe defined
    s.completeRun("Kino", r)
    thePoint {
      s.activeRun("Kino") shouldBe None
      s.activeRuns()      shouldBe empty
      s.loadChunks("Kino", r) shouldBe empty
    }
  }

  "markPlanIncomplete" should "raise the marker's own write failure when the abandoning completeRun fails too" in {
    val markerLost  = new RuntimeException("marker write failed")
    val cleanupLost = new RuntimeException("completeRun failed")
    val s = new InMemoryChunkScrapeStore {
      override def storeChunk(cinema: String, runId: ChunkRunId, key: String, chunk: StoredChunk, at: Instant): Unit =
        throw markerLost
      override def completeRun(cinema: String, runId: ChunkRunId): Unit = throw cleanupLost
    }
    val r = s.startRun("Kino", Seq("a"), now, stale).get
    val raised = the[RuntimeException] thrownBy s.markPlanIncomplete("Kino", r, now)
    thePoint {
      raised shouldBe theSameInstanceAs(markerLost)
      raised.getSuppressed.toSeq shouldBe Seq(cleanupLost)
    }
  }

  "activeRuns" should "list every cinema's active run" in {
    val s = store
    s.startRun("A", Seq("x"), now, stale)
    s.startRun("B", Seq("y"), now, stale)
    thePoint {
      s.activeRuns().map(_.cinema).toSet shouldBe Set("A", "B")
    }
  }
}
