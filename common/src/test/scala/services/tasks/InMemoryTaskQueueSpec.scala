package services.tasks

import models.TaskType

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant
import scala.concurrent.duration._
import models.EnqueueResult
import tools.ThePoint.thePoint

class InMemoryTaskQueueSpec extends AnyFlatSpec with Matchers {
  import TaskType._

  private val t0 = Instant.parse("2026-06-07T12:00:00Z")

  /** A queue holding "scrape|x", claimed by w1 for a minute at t0. */
  private def scrapeClaimedByW1(): (InMemoryTaskQueue, Task) = {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    (q, q.claim(WorkerId("w1"), 1.minute, t0).get)
  }

  "enqueue" should "add a new task and dedup a second with the same key while active" in {
    val q = new InMemoryTaskQueue
    thePoint {
      q.enqueue(ScrapeCinema, "scrape|kino-x", submittedAt = t0) shouldBe EnqueueResult.Added
      q.enqueue(ScrapeCinema, "scrape|kino-x", submittedAt = t0) shouldBe EnqueueResult.Duplicate
      q.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 1L
    }
  }

  "raise" should "move a waiting task forward in the claim order, never back, and leave a claimed one alone" in {
    // the identity model's input gate (2026-11-06): its ask of a question queued 7 days behind waited for an idle queue
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "first", submittedAt = t0)
    q.enqueue(ScrapeCinema, "behind", submittedAt = t0, claimAhead = -(7.days))
    q.raise("behind", t0.minusSeconds(60)) shouldBe true
    q.claim(WorkerId("w1"), 1.minute, t0).get.dedupKey shouldBe "behind"
    q.raise("first", t0.plusSeconds(3600)) shouldBe true                  // already ahead of it: keeps its place
    q.enqueue(ScrapeCinema, "later", submittedAt = t0.plusSeconds(10))
    thePoint {
      q.claim(WorkerId("w1"), 1.minute, t0.plusSeconds(20)).get.dedupKey shouldBe "first"
      q.raise("first", t0) shouldBe false                                     // claimed: left alone
      q.raise("nothing", t0) shouldBe false
    }
  }

  it should "allow re-enqueue once the prior task is completed (removed)" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|kino-x", submittedAt = t0)
    val task = q.claim(WorkerId("w1"), 1.minute, t0).get
    q.complete(task.id, WorkerId("w1"))
    thePoint {
      q.enqueue(ScrapeCinema, "scrape|kino-x", submittedAt = t0.plusSeconds(60)) shouldBe EnqueueResult.Added
    }
  }

  // Parity with MongoTaskQueue, whose answer is the update's matched count: a waiting task
  // that already carries these fields still runs with them, so the amend is reported.
  "amendWaiting" should "report an amend whenever the waiting task carries the fields afterwards" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ResolveImdbId, "resolve|x", Map("title" -> "X"), submittedAt = t0)
    thePoint {
      q.amendWaiting("resolve|x", Map("retryMiss" -> "true")) shouldBe true
      q.amendWaiting("resolve|x", Map("retryMiss" -> "true")) shouldBe true
      q.amendWaiting("resolve|x", Map.empty) shouldBe false
      q.claim(WorkerId("w1"), 1.minute, t0).get.payload shouldBe Map("title" -> "X", "retryMiss" -> "true")
    }
  }

  it should "leave a worked-on task alone" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ResolveImdbId, "resolve|x", Map("title" -> "X"), submittedAt = t0)
    q.claim(WorkerId("w1"), 1.minute, t0)
    thePoint {
      q.amendWaiting("resolve|x", Map("force" -> "true")) shouldBe false
    }
  }

  "claim" should "hand out the oldest waiting task first (FIFO) and carry the payload" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|b", Map("k" -> "vb"), submittedAt = t0.plusSeconds(10))
    q.enqueue(ImdbRating, "imdb|a", Map("k" -> "va"), submittedAt = t0)
    val first = q.claim(WorkerId("w1"), 1.minute, t0).get
    thePoint {
      first.dedupKey shouldBe "imdb|a"
      first.payload shouldBe Map("k" -> "va")
      q.claim(WorkerId("w1"), 1.minute, t0).get.dedupKey shouldBe "imdb|b"
      q.claim(WorkerId("w1"), 1.minute, t0) shouldBe None // nothing left waiting
    }
  }

  // A first share card is placed a day ahead of the backlog. That must reorder the claim
  // without making the task look a day old: the head-of-line gauge ages from `enqueuedAt`.
  it should "claim a task enqueued with claimAhead first, yet report when it was really enqueued" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ImdbRating, "imdb|backlog", submittedAt = t0)
    q.enqueue(RenderShareCard, "share-card|first", submittedAt = t0.plusSeconds(600), claimAhead = 1.day)
    val summary = q.monitor(10).active.find(_.dedupKey == "share-card|first").get
    thePoint {
      summary.claimableSince shouldBe t0.plusSeconds(600)
      q.claim(WorkerId("w1"), 1.minute, t0.plusSeconds(600)).get.dedupKey shouldBe "share-card|first"
    }
  }

  it should "not hand the same task to a second claim" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    thePoint {
      q.claim(WorkerId("w1"), 1.minute, t0) should be(defined)
      q.claim(WorkerId("w2"), 1.minute, t0) shouldBe None
    }
  }

  "complete" should "remove the task only when the caller still holds the lease" in {
    val (q, task) = scrapeClaimedByW1()
    q.complete(task.id, WorkerId("w2")) // wrong owner — no-op
    q.countByState().getOrElse(TaskState.WorkedOn, 0L) shouldBe 1L
    q.complete(task.id, WorkerId("w1")) // real owner — removed outright (no tombstone)
    thePoint {
      q.countByState() shouldBe empty
    }
  }

  "release" should "return a task to waiting so it can be claimed again" in {
    val (q, task) = scrapeClaimedByW1()
    q.release(task.id, WorkerId("w1"), Some("transient"))
    val again = q.claim(WorkerId("w1"), 1.minute, t0).get
    thePoint {
      again.dedupKey shouldBe "scrape|x"
      again.attempts shouldBe 2 // claimed twice
    }
  }

  it should "hold a task back from claim until its notBefore backoff elapses" in {
    val (q, task) = scrapeClaimedByW1()
    q.release(task.id, WorkerId("w1"), Some("transient"), notBefore = Some(t0.plusSeconds(30)))
    thePoint {
      q.claim(WorkerId("w1"), 1.minute, t0.plusSeconds(10)) shouldBe None                                   // still backed off
      q.claim(WorkerId("w1"), 1.minute, t0.plusSeconds(30)).map(_.dedupKey) shouldBe Some("scrape|x")       // window elapsed
    }
  }

  it should "not let a backed-off task block a newer, eligible one" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|old", submittedAt = t0)                                      // oldest
    val old = q.claim(WorkerId("w1"), 1.minute, t0).get
    q.release(old.id, WorkerId("w1"), Some("transient"), notBefore = Some(t0.plusSeconds(60)))            // held back
    q.enqueue(ScrapeCinema, "scrape|new", submittedAt = t0.plusSeconds(5))
    thePoint {
      q.claim(WorkerId("w1"), 1.minute, t0.plusSeconds(10)).map(_.dedupKey) shouldBe Some("scrape|new")     // skips the backed-off old one
    }
  }

  it should "clear a stale backoff window when re-released without one (immediately claimable)" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    val t1 = q.claim(WorkerId("w1"), 1.minute, t0).get
    q.release(t1.id, WorkerId("w1"), Some("transient"), notBefore = Some(t0.plusSeconds(300)))
    val t2 = q.claim(WorkerId("w1"), 1.minute, t0.plusSeconds(300)).get
    q.release(t2.id, WorkerId("w1"), None, notBefore = None)                                               // no-handler-style release
    thePoint {
      q.claim(WorkerId("w1"), 1.minute, t0.plusSeconds(301)).map(_.dedupKey) shouldBe Some("scrape|x")
    }
  }

  it should "give the attempt back when released with refundAttempt, so an untried claim costs no retry budget" in {
    // `claim` charges an attempt up front, so a claim that was refused before any
    // work ran (circuit open) burns retry budget identically to a real failure —
    // which is how 68 fast-fails walked the UK Odeon chunks to attempts 5-6 in nine
    // minutes on 2026-07-28 without a single one reaching the wire.
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    val first = q.claim(WorkerId("w1"), 1.minute, t0).get
    first.attempts shouldBe 1
    q.release(first.id, WorkerId("w1"), Some("circuit open"), notBefore = None, refundAttempt = AttemptRefund.Refund)
    thePoint {
      q.claim(WorkerId("w1"), 1.minute, t0).get.attempts shouldBe 1   // re-claimed at 1, not 2 — the refund cancelled the charge
    }
  }

  it should "floor a refund at zero rather than drive attempts negative" in {
    val (q, task) = scrapeClaimedByW1()
    q.release(task.id, WorkerId("w1"), None, notBefore = None, refundAttempt = AttemptRefund.Refund)   // 1 → 0
    val again = q.claim(WorkerId("w1"), 1.minute, t0).get
    q.release(again.id, WorkerId("w1"), None, notBefore = None, refundAttempt = AttemptRefund.Refund)  // 1 → 0, not -1
    thePoint {
      q.claim(WorkerId("w1"), 1.minute, t0).get.attempts shouldBe 1
    }
  }

  "reapExpiredLeases" should "return expired worked-on tasks to waiting and guard against a late complete" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    val first = q.claim(WorkerId("w1"), 1.minute, t0).get
    q.reapExpiredLeases(t0.plusSeconds(120)) shouldBe 1 // lease (t0+60s) expired by t0+120s
    val reclaimed = q.claim(WorkerId("w2"), 1.minute, t0.plusSeconds(120)).get
    reclaimed.id shouldBe first.id
    q.complete(first.id, WorkerId("w1")) // original worker's late call — must not remove w2's task
    q.countByState().getOrElse(TaskState.WorkedOn, 0L) shouldBe 1L
    q.complete(reclaimed.id, WorkerId("w2"))
    thePoint {
      q.countByState() shouldBe empty // removed outright (no tombstone)
    }
  }

  it should "not reap a lease that has not yet expired" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|x", submittedAt = t0)
    q.claim(WorkerId("w1"), 5.minutes, t0)
    thePoint {
      q.reapExpiredLeases(t0.plusSeconds(60)) shouldBe 0
    }
  }

  "waitingCount" should "count only WAITING tasks of the given type (not worked-on/completed/other types)" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|a", submittedAt = t0)
    q.enqueue(ScrapeCinema, "scrape|b", submittedAt = t0.plusSeconds(1))
    q.enqueue(ImdbRating, "imdb|c", submittedAt = t0.plusSeconds(2))
    q.waitingCount(ScrapeCinema) shouldBe 2
    q.waitingCount(ImdbRating) shouldBe 1

    val claimed = q.claim(WorkerId("w1"), 1.minute, t0).get // scrape|a → worked_on, no longer waiting
    q.waitingCount(ScrapeCinema) shouldBe 1
    q.complete(claimed.id, WorkerId("w1"))                   // scrape|a → removed
    thePoint {
      q.waitingCount(ScrapeCinema) shouldBe 1        // only scrape|b still waiting
    }
  }

  "monitor" should "list active tasks oldest-first within a state, with their live state, and exclude completed ones" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|a", submittedAt = t0)
    q.enqueue(ImdbRating, "imdb|b", submittedAt = t0.plusSeconds(10))
    q.enqueue(RtRating, "rt|c", submittedAt = t0.plusSeconds(20))
    // Claim the oldest so it shows as worked_on with a worker + lease; complete one so it's removed.
    val claimed = q.claim(WorkerId("w1"), 1.minute, t0).get // scrape|a → worked_on
    q.enqueue(McRating, "mc|d", submittedAt = t0.plusSeconds(30))
    val toFinish = q.claim(WorkerId("w1"), 1.minute, t0).get // imdb|b → worked_on
    q.complete(toFinish.id, WorkerId("w1"))                   // imdb|b → removed

    val snap = q.monitor()
    snap.active.map(_.dedupKey) shouldBe Seq("scrape|a", "rt|c", "mc|d") // oldest-first, completed one gone
    snap.counts.keySet shouldBe Set(TaskState.Waiting, TaskState.WorkedOn) // only active states — no tombstone

    val head = snap.active.head
    head.dedupKey shouldBe "scrape|a"
    head.state shouldBe TaskState.WorkedOn
    head.workerId shouldBe Some(WorkerId("w1"))
    head.leaseExpiresAt shouldBe Some(t0.plusSeconds(60))
    head.id shouldBe claimed.id

    val waiting = snap.active(1)
    thePoint {
      waiting.state shouldBe TaskState.Waiting
      waiting.workerId shouldBe None
      waiting.leaseExpiresAt shouldBe None
    }
  }

  // What an operator watching /tasks wants at the top is what a worker is holding
  // right now; oldest-first alone scatters those few rows through a long waiting
  // backlog (and past the activeLimit once the backlog is deep).
  it should "list worked-on tasks before waiting ones, even when a waiting task is older" in {
    val q = new InMemoryTaskQueue
    // Older, but held back from `claim` by its notBefore, so it stays waiting.
    q.enqueue(ScrapeCinema, "scrape|old-waiting", submittedAt = t0,
      notBefore = Some(t0.plusSeconds(3600)))
    q.enqueue(ImdbRating, "imdb|newer", submittedAt = t0.plusSeconds(10))
    q.enqueue(RtRating, "rt|newest", submittedAt = t0.plusSeconds(20))
    q.claim(WorkerId("w1"), 1.minute, t0) shouldBe defined // imdb|newer → worked_on

    val active = q.monitor().active
    thePoint {
      active.map(_.dedupKey) shouldBe Seq("imdb|newer", "scrape|old-waiting", "rt|newest")
      active.head.state shouldBe TaskState.WorkedOn
    }
  }

  // The head-of-line gauge reads this to tell a task held in backoff from one the
  // pool has not reached (see WorkerTaskMetrics.refreshQueueGauges).
  it should "carry each waiting task's eligibility gate in the monitor snapshot" in {
    val q = new InMemoryTaskQueue
    q.enqueue(ScrapeCinema, "scrape|gated", submittedAt = t0, notBefore = Some(t0.plusSeconds(600)))
    q.enqueue(ImdbRating, "imdb|open", submittedAt = t0)
    thePoint {
      q.monitor().active.map(t => t.dedupKey -> t.nextEligibleAt).toMap shouldBe
        Map("scrape|gated" -> Some(t0.plusSeconds(600)), "imdb|open" -> None)
    }
  }

  it should "cap the listed active tasks at activeLimit while still counting all" in {
    val q = new InMemoryTaskQueue
    (1 to 5).foreach(i => q.enqueue(ScrapeCinema, s"scrape|$i", submittedAt = t0.plusSeconds(i.toLong)))
    val snap = q.monitor(activeLimit = 3)
    thePoint {
      snap.active.map(_.dedupKey) shouldBe Seq("scrape|1", "scrape|2", "scrape|3")
      snap.counts.getOrElse(TaskState.Waiting, 0L) shouldBe 5L
    }
  }
}
