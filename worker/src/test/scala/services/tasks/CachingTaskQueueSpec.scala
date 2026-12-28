package services.tasks

import models.TaskType

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant
import scala.concurrent.duration.*
import models.EnqueueResult

class CachingTaskQueueSpec extends AnyFlatSpec with Matchers {
  import TaskType.*

  private val t0 = Instant.parse("2026-06-07T12:00:00Z")

  /** Counts delegate enqueue calls so a cache-served repeat is observable. */
  private class CountingQueue extends InMemoryTaskQueue {
    var enqueueCalls = 0
    override def enqueue(taskType: TaskType, dedupKey: String, payload: Map[String, String], submittedAt: Instant, notBefore: Option[Instant], claimAhead: FiniteDuration): EnqueueResult = {
      enqueueCalls += 1
      super.enqueue(taskType, dedupKey, payload, submittedAt, notBefore, claimAhead)
    }
  }

  "CachingTaskQueue" should "serve a repeat enqueue of an active key from cache without hitting the delegate" in {
    val delegate = new CountingQueue
    val q = new CachingTaskQueue(delegate)
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0) shouldBe EnqueueResult.Added
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0) shouldBe EnqueueResult.Duplicate
    delegate.enqueueCalls shouldBe 1 // the second was served from the local cache
  }

  it should "keep suppressing while a claimed-but-not-completed task is in flight" in {
    val delegate = new CountingQueue
    val q = new CachingTaskQueue(delegate)
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    q.claim(WorkerId("w1"), 1.minute, t0) // worked_on — still active
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0) shouldBe EnqueueResult.Duplicate
    delegate.enqueueCalls shouldBe 1 // still cached — no round-trip while in flight
  }

  it should "re-hit the delegate after the task completes (cache evicted)" in {
    val delegate = new CountingQueue
    val q = new CachingTaskQueue(delegate)
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    val task = q.claim(WorkerId("w1"), 1.minute, t0).get
    q.complete(task.id, WorkerId("w1"))
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0) shouldBe EnqueueResult.Added
    delegate.enqueueCalls shouldBe 2 // completion evicted the key → a real re-enqueue
  }

  // A failed write says nothing about whether the key is active, so remembering it as
  // active would turn one Mongo blip into `ttl` of every re-enqueue being served
  // "Duplicate" from memory — the task lost for three minutes with no round-trip at all.
  it should "NOT remember a key whose enqueue failed — the next enqueue must hit the delegate" in {
    val delegate = new CountingQueue {
      var failNext = true
      override def enqueue(taskType: TaskType, dedupKey: String, payload: Map[String, String], submittedAt: Instant, notBefore: Option[Instant], claimAhead: FiniteDuration): EnqueueResult =
        if failNext then { failNext = false; enqueueCalls += 1; EnqueueResult.Failed("mongo down") }
        else super.enqueue(taskType, dedupKey, payload, submittedAt, notBefore, claimAhead)
    }
    val q = new CachingTaskQueue(delegate)
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0) shouldBe EnqueueResult.Failed("mongo down")
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0) shouldBe EnqueueResult.Added
    delegate.enqueueCalls shouldBe 2 // the failure was not cached as "active"
  }

  it should "pass claim / waitingCount / monitor / complete through to the delegate" in {
    val delegate = new CountingQueue
    val q = new CachingTaskQueue(delegate)
    q.enqueue(ImdbRating, "imdb|y", submittedAt = t0)
    q.waitingCount(ImdbRating) shouldBe 1
    val task = q.claim(WorkerId("w1"), 1.minute, t0).get
    task.dedupKey shouldBe "imdb|y"
    q.waitingCount(ImdbRating) shouldBe 0
    q.monitor().active.map(_.dedupKey) shouldBe Seq("imdb|y")
    q.complete(task.id, WorkerId("w1"))
    q.countByState() shouldBe empty
  }
}
