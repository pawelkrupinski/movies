package integration

import org.mongodb.scala.{SingleObservableFuture, documentToUntypedDocument}
import tools.SpecTimeouts

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.MovieCodecs
import services.tasks.{MongoTaskQueue, WorkerId}
import models.EnqueueResult
import models.TaskType

import java.time.Instant
import scala.concurrent.Await
import scala.concurrent.duration._
import tools.ThePoint.thePoint

/**
 * Live test of `MongoTaskQueue` against real MongoDB. Requires MONGODB_URI;
 * skips otherwise so CI without secrets keeps passing. Runs in a database
 * of its own, dropped in `afterAll`. Exercises the actual Mongo upsert-dedup, findOneAndUpdate claim,
 * ownership-guarded complete, and lease reaping — the paths the in-memory fake
 * can't prove.
 */
class MongoTaskQueueIntegrationSpec extends AnyFlatSpec with Matchers with tools.IsolatedDatabaseSuite {

  // A database of its own (`IsolatedMongoDatabase` refuses a real cluster), dropped in afterAll.
  protected def databasePurpose: String = "mongo-task-queue"
  private val db = isolated.database
    .withCodecRegistry(MovieCodecs.registry)
  private val collName = "__integration_test_tasks"
  private val queue = new MongoTaskQueue(Some(db), collName)

  private val t0 = Instant.parse("2026-06-07T12:00:00Z")

  "MongoTaskQueue" should "use a relaxed {w:1, j:false} write concern to keep journal-fsync waits off the shared Mongo" in {
    thePoint {
      queue.collectionWriteConcern shouldBe Some(com.mongodb.WriteConcern.W1.withJournal(false))
    }
  }

  it should "add a task then dedup a second with the same key while active" in {
    val key = s"scrape|it-dedup-${System.nanoTime()}"
    thePoint {
      queue.enqueue(TaskType.ScrapeCinema, key, submittedAt = t0) shouldBe EnqueueResult.Added
      queue.enqueue(TaskType.ScrapeCinema, key, submittedAt = t0) shouldBe EnqueueResult.Duplicate
    }
  }

  it should "raise a waiting task forward in the claim order and make it claimable, never back" in {
    // the identity model's input gate (2026-11-06): its ask deduplicated against the same question queued 7 days behind
    val key = s"agreement|it-raise-${System.nanoTime()}"
    queue.enqueue(TaskType.AskQuestion, key, submittedAt = t0, notBefore = Some(t0.plusSeconds(3600)), claimAhead = -(7.days))
    val eligible = s"agreement|it-raise-eligible-${System.nanoTime()}"
    queue.enqueue(TaskType.AskQuestion, eligible, submittedAt = t0)
    queue.raise(eligible, t0.minusSeconds(60)) shouldBe true
    Await.result(db.getCollection(collName).find(org.mongodb.scala.model.Filters.eq("dedupKey", eligible)).head(), SpecTimeouts.Io)
      .get("nextEligibleAt") shouldBe None                                     // eligible already: no eligibility set
    queue.raise(key, t0.minusSeconds(30 * 86400L)) shouldBe true
    val raised = Await.result(db.getCollection(collName).find(org.mongodb.scala.model.Filters.eq("dedupKey", key)).head(), SpecTimeouts.Io)
    thePoint {
      raised.get("submittedAt").map(_.asDateTime.getValue) shouldBe Some(t0.minusSeconds(30 * 86400L).toEpochMilli)
      raised.get("nextEligibleAt").map(_.asDateTime.getValue) shouldBe Some(t0.minusSeconds(30 * 86400L).toEpochMilli)
      queue.raise(key, t0) shouldBe true                                       // already further forward: kept
      Await.result(db.getCollection(collName).find(org.mongodb.scala.model.Filters.eq("dedupKey", key)).head(), SpecTimeouts.Io)
        .get("submittedAt").map(_.asDateTime.getValue) shouldBe Some(t0.minusSeconds(30 * 86400L).toEpochMilli)
    }
  }

  // `countByState` is a single `$group` rather than a `countDocuments` per state,
  // because it runs on the 60s heartbeat AND every /debug request and metrics
  // scrape. Only real Mongo can prove the pipeline shape — the in-memory queue
  // never executes it. The absent-when-zero contract matters: callers (and
  // several unit specs) rely on a state with no rows being MISSING, not 0.
  it should "count both states in one pass" in {
    // Order matters: `drainUntil` claims tasks until it finds its target, so
    // anything enqueued BEFORE it would be dragged to worked_on too. Enqueue the
    // one to claim first, drain it, and only then add the row that must stay
    // waiting.
    val worked = s"scrape|it-count-worked-${System.nanoTime()}"
    queue.enqueue(TaskType.ScrapeCinema, worked, submittedAt = t0)
    val claimed = drainUntil(_.dedupKey == worked, "counter", Instant.now())
    queue.enqueue(TaskType.ScrapeCinema, s"scrape|it-count-waiting-${System.nanoTime()}", submittedAt = t0)

    val counts = queue.countByState()
    queue.complete(claimed.id, WorkerId("counter"))
    thePoint {
      counts.getOrElse(services.tasks.TaskState.Waiting, 0L) should be >= 1L
      counts.getOrElse(services.tasks.TaskState.WorkedOn, 0L) should be >= 1L
    }
  }

  // The `$group` rewrite buckets whatever `state` value it finds, where the old
  // per-state `countDocuments` could only ever answer about the states we named.
  // Without the pipeline's `$match` this leaks an unrecognised state into the map,
  // and /debug + the metrics export render it as a real queue state. Fails on a
  // `$group` with no `$match`; passes on both the old and the guarded new version.
  it should "never report a state outside the two the queue defines" in {
    val doc = org.mongodb.scala.Document(
      "_id" -> s"it-bogus-${System.nanoTime()}",
      "dedupKey" -> s"bogus|${System.nanoTime()}",
      "taskType" -> TaskType.ScrapeCinema.name,
      "state" -> "not_a_real_state",
      "active" -> false)
    Await.result(db.getCollection(collName).insertOne(doc).toFuture(), SpecTimeouts.Io)

    thePoint {
      queue.countByState().keySet should contain theSameElementsAs
        queue.countByState().keySet.intersect(services.tasks.TaskState.all.toSet)
      queue.countByState() should not contain key ("not_a_real_state")
    }
  }

  // A row of a task type this build does not know is, almost always, one a NEWER image queued and this
  // one meets on a rollback: deleting it lost that work. It is left queued, untouched, for an image that
  // knows it — and never even leased here, so it cannot hold a claim loop on it either (a leased unknown
  // row was reaped back to waiting and claimed again every lease, for ever).
  it should "leave a row of an unknown task type queued, untouched, and claim the next task instead" in {
    val unknown = s"it-unknown-${System.nanoTime()}"
    val doc = org.mongodb.scala.Document(
      "_id" -> unknown, "taskType" -> "QueuedByANewerImage", "dedupKey" -> s"newer|$unknown",
      "payload" -> org.mongodb.scala.Document(), "state" -> services.tasks.TaskState.Waiting, "active" -> true,
      "submittedAt" -> new java.util.Date(t0.minusSeconds(86400L * 365).toEpochMilli), "attempts" -> 0)
    Await.result(db.getCollection(collName).insertOne(doc).toFuture(), SpecTimeouts.Io)
    val key = s"scrape|it-after-unknown-${System.nanoTime()}"
    queue.enqueue(TaskType.ScrapeCinema, key, submittedAt = t0.minusSeconds(86400L * 300)) shouldBe EnqueueResult.Added

    val claimed = queue.claim(WorkerId("w-unknown"), 5.minutes, t0)
    claimed.map(_.dedupKey) shouldBe Some(key)
    claimed.foreach(t => queue.complete(t.id, WorkerId("w-unknown")))

    val row = Await.result(db.getCollection(collName).find(
      org.mongodb.scala.model.Filters.eq("_id", unknown)).headOption(), SpecTimeouts.Io)
    Await.result(db.getCollection(collName).deleteOne(org.mongodb.scala.model.Filters.eq("_id", unknown)).toFuture(), SpecTimeouts.Io)
    withClue("the unknown row is still there, waiting, never leased: ") {
      thePoint {
        row.map(_.getString("state")) shouldBe Some(services.tasks.TaskState.Waiting)
        row.map(_.getInteger("attempts", -1)) shouldBe Some(0)
        row.flatMap(r => Option(r.getString("workerId"))) shouldBe None
      }
    }
  }

  // ...but a type no image will ever know again (retired with its handler) would then sit there for good. The
  // lease reaper drops an unknown-type row once it has waited longer than any rollback lasts
  // (`MongoTaskQueue.RetiredTaskTypeAfter`), and leaves a younger one for the newer image to come back to.
  // Meanwhile neither counts as this build's waiting work.
  it should "drop an unknown-type row only once it has waited past RetiredTaskTypeAfter, and never count it" in {
    def unknownRow(id: String, waited: java.time.Duration) = org.mongodb.scala.Document(
      "_id" -> id, "taskType" -> "RetiredLongAgo", "dedupKey" -> s"retired|$id",
      "payload" -> org.mongodb.scala.Document(), "state" -> services.tasks.TaskState.Waiting, "active" -> true,
      "submittedAt" -> new java.util.Date(t0.minus(waited).toEpochMilli),
      "enqueuedAt" -> new java.util.Date(t0.minus(waited).toEpochMilli), "attempts" -> 0)
    val stale = s"it-retired-stale-${System.nanoTime()}"
    val young = s"it-retired-young-${System.nanoTime()}"
    val waitingBefore = queue.countByState().getOrElse(services.tasks.TaskState.Waiting, 0L)
    Await.result(db.getCollection(collName).insertMany(Seq(
      unknownRow(stale, MongoTaskQueue.RetiredTaskTypeAfter.plusHours(1)),
      unknownRow(young, MongoTaskQueue.RetiredTaskTypeAfter.minusHours(1)))).toFuture(), SpecTimeouts.Io)
    withClue("an unknown type is not this build's waiting work: ") {
      queue.countByState().getOrElse(services.tasks.TaskState.Waiting, 0L) shouldBe waitingBefore
      queue.monitor(1000).active.map(_.id) should contain noneOf (stale, young)
    }

    queue.reapExpiredLeases(t0)

    def present(id: String) = Await.result(db.getCollection(collName).countDocuments(
      org.mongodb.scala.model.Filters.eq("_id", id)).toFuture(), SpecTimeouts.Io)
    val remaining = (present(stale), present(young))
    Await.result(db.getCollection(collName).deleteOne(org.mongodb.scala.model.Filters.eq("_id", young)).toFuture(), SpecTimeouts.Io)
    withClue("past the rollback window the row is dropped; within it, kept: ") {
      thePoint { remaining shouldBe ((0L, 1L)) }
    }
  }

  it should "claim the task once, carry its payload, and not hand it out twice" in {
    val key = s"imdb|it-claim-${System.nanoTime()}"
    queue.enqueue(TaskType.ImdbRating, key, Map("title" -> "Dune"), submittedAt = t0)
    val claimed = drainUntil(_.dedupKey == key, "w1", Instant.now()) // now worked_on, owned by w1
    thePoint {
      claimed.payload shouldBe Map("title" -> "Dune")
      // It's leased now, so a further claim can never hand the same task back out.
      queue.claim(WorkerId("w2"), 5.minutes, t0).foreach(t => t.dedupKey should not be key)
    }
  }

  it should "amend a WAITING task's payload, but leave a worked-on one as it was claimed" in {
    val key = s"resolve-imdbid|it-amend-${System.nanoTime()}"
    queue.enqueue(TaskType.ResolveImdbId, key, Map("title" -> "Tosca"), submittedAt = t0)
    queue.amendWaiting(key, Map("retryMiss" -> "true")) shouldBe true
    val claimed = drainUntil(_.dedupKey == key, "w1", Instant.now())
    val amendedWhileWorkedOn = queue.amendWaiting(key, Map("force" -> "true"))
    queue.complete(claimed.id, WorkerId("w1"))
    thePoint {
      claimed.payload shouldBe Map("title" -> "Tosca", "retryMiss" -> "true")
      amendedWhileWorkedOn shouldBe false
    }
  }

  it should "remove on complete only for the holder, and allow re-enqueue after" in {
    val key = s"scrape|it-complete-${System.nanoTime()}"
    queue.enqueue(TaskType.ScrapeCinema, key, submittedAt = t0)
    val task = drainUntil(_.dedupKey == key, "w1", Instant.now())
    queue.complete(task.id, WorkerId("intruder")) // wrong owner — no-op
    queue.enqueue(TaskType.ScrapeCinema, key, submittedAt = t0) shouldBe EnqueueResult.Duplicate
    queue.complete(task.id, WorkerId("w1")) // real owner — removes the task outright
    thePoint {
      queue.enqueue(TaskType.ScrapeCinema, key, submittedAt = t0) shouldBe EnqueueResult.Added
    }
  }

  it should "time out a task stuck in processing past its lease" in {
    val key = s"detail|it-reap-${System.nanoTime()}"
    queue.enqueue(TaskType.EnrichDetails, key, submittedAt = t0)
    // Leased at t0 for 1 ms, reaped at a second past it: the lease is judged on the instants
    // handed in, so no real time has to pass for it to run out.
    drainUntil(_.dedupKey == key, "w1", lease = 1.millis, now = t0)
    thePoint {
      queue.reapExpiredLeases(t0.plusSeconds(1)) should be >= 1
      // Back to waiting → claimable again.
      drainUntil(_.dedupKey == key, "w2", Instant.now()).dedupKey shouldBe key
    }
  }

  it should "expose a monitor snapshot listing live active tasks with their state" in {
    val workKey = s"imdb|it-mon-work-${System.nanoTime()}"
    queue.enqueue(TaskType.ImdbRating, workKey, Map("title" -> "Heat"), submittedAt = t0)
    val worked = drainUntil(_.dedupKey == workKey, "mon-w1", Instant.now()) // workKey → worked_on, owned by mon-w1
    // Enqueue the waiting task only AFTER draining, with the newest submittedAt,
    // so `drainUntil` (which leases every task it passes) can never claim it.
    val waitKey = s"scrape|it-mon-wait-${System.nanoTime()}"
    queue.enqueue(TaskType.ScrapeCinema, waitKey, submittedAt = Instant.now())

    val snap = queue.monitor(500)
    val mine = snap.active.filter(t => t.dedupKey == waitKey || t.dedupKey == workKey)
    mine.map(_.dedupKey).toSet shouldBe Set(waitKey, workKey)

    val waiting = mine.find(_.dedupKey == waitKey).get
    waiting.state shouldBe services.tasks.TaskState.Waiting
    waiting.taskType shouldBe "ScrapeCinema"
    waiting.workerId shouldBe None

    val workedSummary = mine.find(_.dedupKey == workKey).get
    workedSummary.state shouldBe services.tasks.TaskState.WorkedOn
    workedSummary.workerId shouldBe Some(WorkerId("mon-w1"))
    workedSummary.leaseExpiresAt should be (defined)
    workedSummary.id shouldBe worked.id

    // A completed task is removed — gone from the active listing.
    queue.complete(worked.id, WorkerId("mon-w1"))
    thePoint {
      queue.monitor(500).active.map(_.dedupKey) should not contain workKey
    }
  }

  // The monitor's state priority is a per-state query in Mongo, not one sort, so
  // only real Mongo proves the two queries compose into "worked-on first, each
  // group oldest-first" — the in-memory queue sorts a Seq instead.
  it should "list worked-on tasks before waiting ones, even when a waiting task is older" in {
    // Oldest, but its notBefore keeps `claim` (and so `drainUntil`) off it forever.
    val oldWaitKey = s"chunk|it-mon-order-wait-${System.nanoTime()}"
    queue.enqueue(TaskType.ScrapeChunk, oldWaitKey, submittedAt = t0,
      notBefore = Some(Instant.now().plusSeconds(3600)))
    val workKey = s"imdb|it-mon-order-work-${System.nanoTime()}"
    queue.enqueue(TaskType.ImdbRating, workKey, submittedAt = t0.plusSeconds(60))
    drainUntil(_.dedupKey == workKey, "mon-order-w1", Instant.now())

    val listed = queue.monitor(500).active
      .map(t => (t.dedupKey, t.state))
      .filter { case (key, _) => key == oldWaitKey || key == workKey }
    thePoint {
      listed shouldBe Seq(
        workKey    -> services.tasks.TaskState.WorkedOn,
        oldWaitKey -> services.tasks.TaskState.Waiting)
    }
  }

  // The `notBefore` enqueue path — `setOnInsert("nextEligibleAt")` gated by the same
  // `claim` filter the release-backoff uses. Only real Mongo proves the on-insert
  // write + the eligibility query agree; it's what the chunk-scrape spread relies on.
  it should "hold a task back from claim until its notBefore, then hand it out" in {
    val key        = s"chunk|it-notbefore-${System.nanoTime()}"
    val eligibleAt = Instant.now().plusSeconds(3600) // an hour out, so "now" is before it
    thePoint {
      queue.enqueue(TaskType.ScrapeChunk, key, submittedAt = t0, notBefore = Some(eligibleAt)) shouldBe EnqueueResult.Added
      // Before its window opens the queue never hands this task out, even though it's
      // the oldest by submittedAt — the nextEligibleAt gate excludes it.
      claimableKeysAt(eligibleAt.minusSeconds(60)) should not contain key
      // Once `now` reaches notBefore it becomes claimable.
      claimableKeysAt(eligibleAt) should contain (key)
    }
  }

  // The head-of-line gauge reads the gate off the monitor snapshot to tell a task held
  // back on purpose from one the pool has not reached — only real Mongo proves the
  // document field and the summary's decode agree.
  it should "carry a waiting task's eligibility gate in the monitor snapshot" in {
    val key        = s"chunk|it-monitor-gate-${System.nanoTime()}"
    val eligibleAt = Instant.now().plusSeconds(3600).truncatedTo(java.time.temporal.ChronoUnit.MILLIS)
    thePoint {
      queue.enqueue(TaskType.ScrapeChunk, key, submittedAt = t0, notBefore = Some(eligibleAt)) shouldBe EnqueueResult.Added
      queue.monitor(5000).active.find(_.dedupKey == key).flatMap(_.nextEligibleAt) shouldBe Some(eligibleAt)
    }
  }

  // `claimAhead` writes two instants — the claim-order `submittedAt` and the real
  // `enqueuedAt` — and only real Mongo proves the summary decodes the one the gauge ages from.
  it should "carry a claimAhead task's real enqueue instant in the monitor snapshot" in {
    val key = s"share-card|it-claim-ahead-${System.nanoTime()}"
    queue.enqueue(TaskType.RenderShareCard, key, submittedAt = t0, claimAhead = 1.day) shouldBe EnqueueResult.Added
    val summary = queue.monitor(5000).active.find(_.dedupKey == key).get
    thePoint {
      summary.submittedAt shouldBe t0.minus(java.time.Duration.ofDays(1))
      summary.claimableSince shouldBe t0
    }
  }

  /** Every dedupKey the queue will hand out at `now` (drains the eligible set,
   *  leasing each — harmless, the spec's database is dropped in afterAll). */
  private def claimableKeysAt(now: Instant): Set[String] = {
    val keys = scala.collection.mutable.Set.empty[String]
    var next = queue.claim(WorkerId("nb-probe"), 5.minutes, now)
    while (next.isDefined) { keys += next.get.dedupKey; next = queue.claim(WorkerId("nb-probe"), 5.minutes, now) }
    keys.toSet
  }

  // Claim repeatedly until the task matching `p` is handed out (other tests'
  // leftovers may be claimed first; harmless — they just lease and stay).
  private def drainUntil(p: services.tasks.Task => Boolean, worker: String, now: Instant,
                         lease: FiniteDuration = 5.minutes) = {
    var found: Option[services.tasks.Task] = None
    var tries = 0
    while (found.isEmpty && tries < 50) {
      queue.claim(WorkerId(worker), lease, now) match {
        case Some(t) if p(t) => found = Some(t)
        case Some(_)         => () // someone else's task; leave it leased
        case None            => tries = 50
      }
      tries += 1
    }
    found.getOrElse(fail(s"task matching predicate never appeared"))
  }
}
