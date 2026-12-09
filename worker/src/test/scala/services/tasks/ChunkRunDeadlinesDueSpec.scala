package services.tasks

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.tasks.ChunkRunDeadlines.Due

import java.time.Instant
import scala.concurrent.duration.*

/** What a run is owed at a deadline, decided over values alone. */
class ChunkRunDeadlinesDueSpec extends AnyFlatSpec with Matchers {
  private val created = Instant.parse("2026-12-08T10:00:00Z")
  private val run     = ChunkRun("multikino", ChunkRunId("r1"), Seq("a", "b"), created)
  private val limit   = 1.hour

  "ChunkRunDeadlines.due" should "be complete once every expected chunk is stored, even past the deadline" in {
    ChunkRunDeadlines.due(run, Set("a", "b", "x"), created.plusSeconds(7200), limit) shouldBe Due.Complete
  }

  it should "be abandoned past the deadline with a chunk missing" in {
    ChunkRunDeadlines.due(run, Set("a"), created.plusSeconds(3601), limit) shouldBe Due.Abandoned
  }

  it should "be pending before the deadline with a chunk missing" in {
    ChunkRunDeadlines.due(run, Set("a"), created.plusSeconds(60), limit) shouldBe Due.Pending
  }
}
