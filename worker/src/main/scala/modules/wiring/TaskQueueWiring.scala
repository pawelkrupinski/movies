package modules.wiring

import scala.concurrent.duration.DurationLong

import models.TaskFinished
import services.freshness.{FreshnessStore, MongoFreshnessStore}
import services.schedule.{AlwaysClaimScheduledRunStore, MongoScheduledRunStore, ScheduledRunStore}
import services.tasks.MeteredTaskQueue
import services.tasks.{CachingTaskQueue, LivenessWatchdog, MongoTaskQueue, TaskQueue, TaskWorker, WorkerHeartbeat}
import settings.{HeapDumpDirectory, LivenessStaleAfter, WorkerPoolSize}

/** The durable task queue every scrape / enrichment rides, the freshness stamps
 *  and cluster-wide run claims the reapers schedule from, and the fixed pool
 *  that drains the queue — with its heartbeat and wedged-JVM watchdog. */
trait TaskQueueWiring { self: WorkerWiring =>
  private val DefaultLivenessStaleAfter = 5.minutes

  // Metered (counts every enqueue attempt, incl. cache-served duplicates) wraps the
  // local dedup cache (skips the redundant enqueue round-trip) wraps Mongo.
  // Held so its occupancy can be published (`kinowo_worker_cache_*`); the queue
  // itself is consumed through the `TaskQueue` abstraction below.
  lazy val taskDedupCache: CachingTaskQueue = new CachingTaskQueue(new MongoTaskQueue(mongoConnection.database))
  lazy val taskQueue: TaskQueue = new MeteredTaskQueue(taskDedupCache, taskPipelineMetrics)
  lazy val freshnessStore: FreshnessStore = new MongoFreshnessStore(mongoConnection.database, sleep = sleep)

  // THE REAPER-BACKOFF THROTTLE IS GONE, and the shape of what it was is worth a
  // paragraph because the enqueue caps it shared are still here.
  //
  // It let something outside the worker say "you are CPU-starved, ease off": the
  // reapers trimmed enqueue and the pool duty-cycled, so the box earned idle. Its
  // producer was Fly's shared-CPU credit balance — an in-process poller against
  // `api.fly.io`, backstopped by a Grafana webhook POSTing to
  // `kinowo-worker*.internal:9000/throttle` over 6PN. Credit is a Fly billing concept
  // with no counterpart for a pod on a dedicated eight-core box, and the poller had
  // been failing open since the org's read-only tokens were revoked, so by the time
  // the platform went the whole path had been inert for weeks. It was deleted rather
  // than re-pointed at a k3s signal because nothing had asked it to do anything in
  // that time. `ScrapeCadence.MaxEnqueuePerTick` / `MaxOutstandingScrapeTasks` and
  // `ScrapeReaper`'s boot ramp and spread survive it: those smooth the load the
  // reaper itself creates and never needed an external opinion.
  //
  // A restart primitive went with it. A sustained credit floor used to exit non-zero
  // so Fly rescheduled the machine; that was dropped 2026-07-03 when the floor turned
  // out to be STRUCTURAL (steady CPU just over the earn rate), making the restart a
  // self-inflicted ~45-min loop that PREVENTED the recovery it meant to force —
  // measured 4 restarts/3h while the box was near-idle. After that both throttle paths
  // only alarmed, and with the paths gone the primitive had no caller at all.

  // Cluster-wide occurrence claims gate the reapers' recurring ticks so each
  // scheduled occurrence runs on ONE machine (rotating), not on every machine.
  // Absent Mongo (local dev opt-out) → always-claim, i.e. run unlocked.
  lazy val scheduledRunStore: ScheduledRunStore =
    mongoConnection.database
      .map(db => new MongoScheduledRunStore(db.getCollection[org.mongodb.scala.bson.collection.immutable.Document]("scheduled_runs"), clock))
      .getOrElse(AlwaysClaimScheduledRunStore)

  // A fixed pool of workers, each fetching and running ONE task at a time — so
  // the number of scrapes/enrichments in flight at once is hard-capped at the
  // pool size and a backlog can't peg the box. (Replaces the old single batch
  // poller that claimed up to 20 tasks per tick onto a shared-budget EC.)
  def workerPoolSize: WorkerPoolSize = configuration.workerPoolSize(TaskQueueWiring.DefaultWorkerPoolSize)
  lazy val taskWorker = {
    // Each completed task announces itself (TaskFinished): the chunked-scrape coordinator
    // enqueues a run's reduce off its last chunk, and a share-card render re-projects its film.
    // Claims / outcomes / handler durations are reported to the Prometheus metrics (`taskPipelineMetrics`).
    // A task dropped without an answer is remembered when it is a rating question, so the reaper does not ask it again.
    val settlement = new services.tasks.TaskSettlement(taskQueue, taskPipelineMetrics,
      onCompleted = task => { ratingGiveUps.answered(task); eventBus.publish(TaskFinished(task.taskType, task.dedupKey, task.payload)) },
      onDropped = ratingGiveUps.dropped, clock = clock)
    val handlers = Seq(scrapeCinemaHandler, enrichDetailsHandler, readVenuePageHandler, scrapeChunkHandler, scrapeChunkReduceHandler) ++
      ratingHandlers ++ operatorHandlers ++ shareCardHandlers ++ auditHandlers ++ agreementHandlers
    managedResources.stopping(new TaskWorker(taskQueue, new services.tasks.TaskDispatch(handlers, settlement, stopwatch),
      new services.tasks.TaskLeaseReaper(taskQueue, clock = clock, ticks = ticks, scheduler = threadPools.scheduler("task-reaper")),
      poolSize = workerPoolSize, observer = taskPipelineMetrics, clock = clock, sleep = sleep, stopwatch = stopwatch, threadPools = threadPools))
  }
  // Logs queue depth every minute so a CPU-credit/steal episode can be correlated
  // with the scrape/enrich backlog that drove it (the diagnostic that was missing
  // when the 2026-06-12 worker-steal episode had to be reconstructed from metrics).
  lazy val workerHeartbeat = managedResources.stopping(new WorkerHeartbeat(taskQueue, now = () => clock.millis(), ticks = ticks, threadPools = threadPools))

  // Last-resort backstop for a WEDGED-but-alive JVM (the 2026-06-23 heap OOM, where
  // the process limped on for ~2h answering /health 200 because the OOM had killed
  // its worker threads but not the process, and the throttle watchdog couldn't see
  // it — the credit poller failed open to "healthy"). The LivenessWatchdog watches
  // the heartbeat pulse and, if it stalls past the threshold, dumps the about-to-die
  // heap to the Fly volume (so a leak-vs-too-tight analysis is possible offline) and
  // exits non-zero so Fly reschedules. Threshold sits several heartbeat intervals
  // above the 1-min pulse so GC jitter never trips it.
  def livenessStaleAfter: LivenessStaleAfter = configuration.livenessStaleAfter(LivenessStaleAfter(DefaultLivenessStaleAfter))
  def heapDumpDirectory: HeapDumpDirectory   = configuration.heapDumpDirectory
  lazy val livenessWatchdog = managedResources.stopping(new LivenessWatchdog(
    lastBeatMillis     = () => workerHeartbeat.lastTickMillis,
    timing             = LivenessWatchdog.Timing(livenessStaleAfter),
    onWedged           = () => { val _ = tools.HeapDumper.dump(heapDumpDirectory.value, tools.HeapDumper.Wedged, clock); sys.exit(70) },
    now                = () => clock.millis(),
    ticks              = ticks, threadPools = threadPools))
}

object TaskQueueWiring {
  /** `KINOWO_WORKER_POOL_SIZE`'s compiled-in default. */
  val DefaultWorkerPoolSize: WorkerPoolSize = WorkerPoolSize(4)
}
