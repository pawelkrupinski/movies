package services.tasks

import java.time.Instant

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import settings.ScrapeChunkSpread

/** The pure decisions of a chunk's scrape: whether a page's memo stands, and when a fan-out's chunks become claimable. */
class ChunkDecisionsSpec extends AnyFlatSpec with Matchers {
  private val entry = ChunkPageMemo.Entry("5:1", "v1", "slice")

  "A page's memo" should "stand for the same page read by the same parser" in {
    ChunkPageMemo.judge(Some(entry), "5:1", "v1") shouldBe ChunkPageMemo.Reuse("slice")
  }

  it should "say why a page is parsed again" in {
    ChunkPageMemo.judge(None, "5:1", "v1") shouldBe ChunkPageMemo.Reparse(ChunkPageMemoMetrics.New)
    ChunkPageMemo.judge(Some(entry), "6:2", "v1") shouldBe ChunkPageMemo.Reparse(ChunkPageMemoMetrics.Changed)
    ChunkPageMemo.judge(Some(entry), "5:1", "v2") shouldBe ChunkPageMemo.Reparse(ChunkPageMemoMetrics.Parser)
    ChunkPageMemo.judge(Some(entry), "6:2", "v2") shouldBe ChunkPageMemo.Reparse(ChunkPageMemoMetrics.Changed)
  }

  private val now = Instant.parse("2026-12-01T10:00:00Z")

  "A fan-out's spread" should "be clamped to a third of the run's timeout" in {
    ChunkFanOut.windowMillis(ScrapeChunkSpread(30.minutes), 30.minutes) shouldBe 10.minutes.toMillis
    ChunkFanOut.windowMillis(ScrapeChunkSpread(2.minutes), 30.minutes) shouldBe 2.minutes.toMillis
  }

  it should "stagger chunks evenly across the window" in {
    ChunkFanOut.eligibility(now, 1000L, 4) shouldBe Seq(0L, 250L, 500L, 750L).map(ms => Some(now.plusMillis(ms)))
  }

  it should "make every chunk claimable at once without a window or with a single chunk" in {
    ChunkFanOut.eligibility(now, 0L, 3) shouldBe Seq(None, None, None)
    ChunkFanOut.eligibility(now, 1000L, 1) shouldBe Seq(None)
  }

  it should "note the spread only when chunks are staggered" in {
    ChunkFanOut.spreadNote(90000L, 4) shouldBe ", spread over 90s"
    ChunkFanOut.spreadNote(0L, 4) shouldBe ""
    ChunkFanOut.spreadNote(90000L, 1) shouldBe ""
  }
}
