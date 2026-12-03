package services.tasks

import java.time.Instant

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.freshness.Freshness

/** The pure decisions split out of the task package's mixed methods: each a value in, a value out, no queue, store or clock. */
class TaskPureDecisionsSpec extends AnyFlatSpec with Matchers {

  private val now = Instant.parse("2026-12-03T10:00:00Z")

  "A metered enqueue" should "be counted under the label of its answer" in {
    MeteredTaskQueue.labelOf(EnqueueResult.Added) shouldBe WorkerTaskMetrics.EnqueueResult.Added
    MeteredTaskQueue.labelOf(EnqueueResult.Duplicate) shouldBe WorkerTaskMetrics.EnqueueResult.Deduped
    MeteredTaskQueue.labelOf(EnqueueResult.Failed("down")) shouldBe WorkerTaskMetrics.EnqueueResult.Failed
  }

  "A scrape enqueue's budget" should "be spent only by a venue that added a task" in {
    ScrapeEnqueuer.spentAfter(1.0, Enqueued(1, 0), 2.5) shouldBe 3.5
    ScrapeEnqueuer.spentAfter(1.0, Enqueued.Zero, 2.5) shouldBe 1.0
    ScrapeEnqueuer.spentAfter(1.0, Enqueued(0, 1), 2.5) shouldBe 1.0
  }

  "A scrape enqueue's admission" should "stop at the cap and admit up to it" in {
    val room = new ScrapeAdmission(1, Freshness.DefaultScrapeTtl, 1.minute).unbounded
    ScrapeEnqueuer.admits(Enqueued(1, 0), 1.0, cap = 2, room, "k") shouldBe true
    ScrapeEnqueuer.admits(Enqueued(2, 0), 2.0, cap = 2, room, "k") shouldBe false
  }

  "A spread tick's summary" should "name what went now and what was deferred, and say nothing for an empty tick" in {
    val plan = Vector(Duration.Zero -> Vector("a" -> "A"), 30.seconds -> Vector("b" -> "B", "c" -> "C"))
    ScrapeTick.spreadSummary(1, plan) shouldBe
      Some("ScrapeReaper enqueued 1 stale cinema(s) now, spreading 2 more across the tick in 1 slice(s).")
    ScrapeTick.spreadSummary(0, Vector(Duration.Zero -> Vector.empty)) shouldBe None
    ScrapeTick.spreadSummary(0, plan).isDefined shouldBe true
  }

  "A chunk run's deadline" should "fire one millisecond after it, at once when already past" in {
    ChunkRunDeadlines.delayMillis(now.plusSeconds(2), now) shouldBe 2001L
    ChunkRunDeadlines.delayMillis(now.minusSeconds(5), now) shouldBe 0L
  }

  "A sweep's notes" should "report the reduces added and the enqueues that failed, each only when there are some" in {
    ChunkRunDeadlines.sweepNotes(Enqueued.Zero) shouldBe (None, None)
    ChunkRunDeadlines.sweepNotes(Enqueued(2, 0)) shouldBe (Some("ChunkScrapeReaper enqueued 2 reduce task(s)."), None)
    ChunkRunDeadlines.sweepNotes(Enqueued(0, 1)) shouldBe
      (None, Some("ChunkScrapeReaper: 1 reduce enqueue(s) failed; the next sweep tries again."))
  }

  "A parked venue's note" should "name the proxy when it is parked on it, and the freshness window otherwise" in {
    ScrapeFreshnessPolicy.parkedNote("k", 3, onProxy = true) should include ("on the residential proxy")
    ScrapeFreshnessPolicy.parkedNote("k", 3, onProxy = false) should (include ("k failed 3 consecutive scrapes; parking it on the normal") and not include "proxy")
  }

  "The recovery note" should "list at most five venues and say nothing when none were parked" in {
    ScrapeFreshnessPolicy.recoveredNote(Nil) shouldBe None
    ScrapeFreshnessPolicy.recoveredNote(Seq("a", "b")).get should endWith ("(a, b)")
    ScrapeFreshnessPolicy.recoveredNote((1 to 6).map(_.toString)).get should (include ("un-parked 6") and endWith ("(1, 2, 3, 4, 5, ...)"))
  }
}
