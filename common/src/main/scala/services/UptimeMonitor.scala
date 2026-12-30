package services

import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicLong, AtomicReference}
import java.util.concurrent.{ConcurrentHashMap, ConcurrentSkipListMap, ScheduledExecutorService}

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try

import com.mongodb.client.model.UpdateOptions
import org.mongodb.scala.model.{Filters, Indexes, Updates}
import org.mongodb.scala.{Document, MongoCollection, MongoDatabase, SingleObservableFuture}
import play.api.Logging
import tools.{MongoTtlIndex, TtlIndexMismatches}
import scala.util.control.NonFatal

/**
 * The in-memory 15-minute buckets behind /uptime, persisted to `uptimeBuckets`: the one
 * implementation of both [[UptimeRecorder]] (what writers need) and [[UptimeHistory]] (what the
 * pages read). Its [[UptimeTier]] says which side of the shared collection this process is on —
 * the worker owns it and only writes, the serving app also polls what other processes wrote.
 *
 * Both ends are BOUNDED, decoupled from the scraper fetch rate:
 *  - WRITES are batched: `recordSuccess`/`recordFailure` only mutate the
 *    in-memory bucket (cheap) and mark it dirty; a daemon flusher writes each
 *    dirty bucket's CUMULATIVE counts via `$set` every `FlushIntervalMs`. A
 *    bucket's hundreds of per-pass records collapse into one write.
 *  - READS are polled, not change-streamed: the serving app does one `find()`
 *    per `PollIntervalMs` instead of reacting to every write, and that `find()`
 *    is BOUNDED to the recently-changeable buckets (`UptimeSync.pollFilter`). So its cost
 *    scales with the number of services in that small window, not with the full
 *    24h of retained history — an unbounded poll re-read the whole collection
 *    every interval and, once every city scraped (so the collection tripled),
 *    dominated the serving vCPU. This replaced a per-write change stream
 *    (UPDATE_LOOKUP) whose full-document lookups pegged the serving vCPU at multi-city
 *    volume, and it drops the change stream's replica-set requirement.
 */
class UptimeMonitor(
  db: Option[MongoDatabase] = None,
  tier: UptimeTier = UptimeTier.Owner,
  // What "now" is for bucketing and the averaging windows; a spec pins it.
  clock: java.time.Clock,
  // service → (bucket timestamp → bucket): the in-memory state the recorder writes, the history
  // reads and the `UptimeSync` merges other processes' buckets into.
  bucketStore: UptimeMonitor.BucketStore = new UptimeMonitor.BucketStore(),
  // Where a bucket TTL index this monitor could not bring into line is recorded — the
  // worker passes its process's one set, which its gauge reads.
  ttlMismatches: TtlIndexMismatches = new TtlIndexMismatches,
  // Where each completed flush / poll / tag reload is reported (`ScheduledTickStale`).
  ticks: tools.TickRecorder = tools.TickRecorder.Unrecorded,
  // Where its flusher / poller scheduler comes from: the root's managed pools; a spec's own threads otherwise.
  threadPools: tools.ThreadPools = tools.ThreadPools.Unmanaged,
  // The wait (millis) between the boot hydrate's attempts: the root's sleep (`tools.Sleep`), a spec's no-op.
  sleep: Long => Unit
) extends UptimeRecorder with UptimeHistory with Logging {
  private val IndexTimeout = 10.seconds
  import UptimeMonitor.*

  // Bucket writes that failed since the last flush reported them, synchronously or in their subscriber.
  private val failedWrites = new AtomicInteger
  private val listeners = new java.util.concurrent.CopyOnWriteArrayList[BucketListener]()

  private val coll: Option[MongoCollection[Document]] = db.map(UptimeMonitor.bucketCollection)
  private val tagColl: Option[MongoCollection[Document]] = db.map(_.getCollection(ServiceTags.Collection))

  // The cross-process reads (boot hydrate + serving-app poll) share this
  // process's bucket map and listener fan-out; see `UptimeSync`. Package-private
  // so a spec can seed buckets the way a polled worker write would.
  private[services] val sync = new UptimeSync(bucketStore, notifyListeners, clock, sleep)
  // Per-service labels ride their own collection; see `ServiceTags`.
  private val serviceTags = new ServiceTags(tagColl)

  // Daemon scheduler running the flusher (always) + poller (serving app only);
  // null until init runs, or if Mongo is absent.
  private val scheduler = new AtomicReference[ScheduledExecutorService]()

  // Index creation + Mongo hydrate run on a thread of the injected pools so app start
  // doesn't block on Mongo round-trips. Records that arrive before
  // hydration finishes write to the in-memory bucket regardless; once
  // hydrate lands, counts merge additively.
  coll.foreach { c =>
    threadPools.virtualThreadEC("uptime-monitor-init").execute { () =>
      // Each step logs its own failure: one that threw ended this thread before the schedules below were armed.
      def step(name: String)(work: => Unit): Unit = tools.ScheduledTick.logged(s"uptime monitor $name", logger)(work)
      step("indexes")(ensureIndexes(c))
      step("service-tag index")(db.foreach(serviceTags.ensureIndex))
      step("hydrate")(sync.hydrate(c))
      step("service-tag load")(tagColl.foreach(serviceTags.load))
      // Schedule background work only AFTER hydrate: flushing absolute cumulative
      // state before the on-disk base is loaded would overwrite Mongo with just
      // this process's fresh increments.
      val exec = threadPools.scheduler("uptime-monitor", threads = 2)
      scheduler.set(exec)
      backgroundSchedule(Some(c), tagColl).foreach { job =>
        val tick   = s"uptime-${job.name}"
        val period = scala.concurrent.duration.Duration(job.periodMs, TimeUnit.MILLISECONDS)
        ticks.started(tick, period, period)
        exec.scheduleWithFixedDelay(() => tools.ScheduledTick.recorded(tick, period, logger, ticks)(job.task()),
          job.periodMs, job.periodMs, TimeUnit.MILLISECONDS)
      }
      tier.startupNote.foreach(note => logger.info(note))
    }
  }

  /** Create the compound index, and bring the bucket TTL index in line with
   *  `BucketTtlSeconds`. The TTL half is [[MongoTtlIndex.reconcile]], which reads
   *  the existing expiry back before touching anything — see its comment for why
   *  the `collMod` this used to fire unconditionally was both unauthorised and a
   *  no-op. The compound index keeps its own `Try` so a TTL that cannot be
   *  reconciled can't skip it.
   *
   *  `reconcile` only when this process OWNS the collection — see [[UptimeTier]]. The
   *  serving app shares `uptimeBuckets` with the worker and gets `ensure`, which creates
   *  the index when absent and otherwise reports rather than rebuilding. */
  private def ensureIndexes(c: MongoCollection[Document]): Unit = {
    tier match {
      case UptimeTier.Owner        => MongoTtlIndex.reconcile(c, "bucket", BucketTtlSeconds, "UptimeMonitor", ttlMismatches)
      case UptimeTier.Surfacing(_) => MongoTtlIndex.ensure(c, "bucket", BucketTtlSeconds, "UptimeMonitor (read tier)")
    }

    val _ = Try {
      Await.result(c.createIndex(
        Indexes.compoundIndex(Indexes.ascending("service"), Indexes.ascending("bucket"))
      ).toFuture(), IndexTimeout)
    }.map(_ => ()).recover { case NonFatal(exception) => logger.error(s"Uptime compound index creation failed: ${exception.getMessage}") }
  }

  /** The recurring background work this monitor runs once hydrate lands, as data
   *  so the CADENCES are assertable without a scheduler or a Mongo round-trip.
   *  Every tier flushes; the [[UptimeTier]] adds its read jobs. */
  private[services] def backgroundSchedule(
    bucketCollection: Option[MongoCollection[Document]],
    tagCollection: Option[MongoCollection[Document]]
  ): Seq[ScheduledJob] = {
    val flushJob = bucketCollection.map(c => ScheduledJob("flush", FlushIntervalMs, () => flush(c)))
    flushJob.toSeq ++ tier.readerJobs(bucketCollection, tagCollection, sync, serviceTags)
  }

  def addListener(f: BucketListener): Unit = { listeners.add(f); () }
  def removeListener(f: BucketListener): Unit = { listeners.remove(f); () }

  def recordSuccess(service: String): Unit = recordSuccessAt(service, clock.instant())

  def recordSuccessAt(service: String, at: java.time.Instant): Unit = countSuccess(service, at, None, fallback = false, ListingThinness.Ordinary)

  def recordSuccess(service: String, durationMs: Long, thin: ListingThinness): Unit =
    countSuccess(service, clock.instant(), Some(durationMs), fallback = false, thin)

  def recordFallbackSuccess(service: String, durationMs: Long, thin: ListingThinness): Unit =
    countSuccess(service, clock.instant(), Some(durationMs), fallback = true, thin)

  private def countSuccess(service: String, at: java.time.Instant, durationMs: Option[Long], fallback: Boolean, thin: ListingThinness): Unit = {
    val bucket = currentBucket(service, at)
    bucket.successes.incrementAndGet()
    durationMs.foreach { ms =>
      bucket.durationSumMs.addAndGet(ms)
      bucket.durationCount.incrementAndGet()
    }
    if fallback then bucket.fallback.set(true)
    if thin == ListingThinness.Thin then bucket.thin.set(true)
    bucket.dirty.set(true)
    notifyListeners(service, bucket)
  }

  def recordEmpty(service: String, durationMs: Long): Unit = {
    val bucket = currentBucket(service, clock.instant())
    bucket.zeroes.incrementAndGet()
    bucket.durationSumMs.addAndGet(durationMs)
    bucket.durationCount.incrementAndGet()
    bucket.dirty.set(true)
    notifyListeners(service, bucket)
  }

  def averageMs1h(service: String, now: java.time.Instant): Option[Long] =
    averageMs(service, Some(bucketTimestamp(now.toEpochMilli - 60 * 60 * 1000L)))

  def averageMsTotal(service: String): Option[Long] = averageMs(service, None)

  /** The mean of the timed calls in the buckets from `sinceBucket` on (all of them when None). */
  private def averageMs(service: String, sinceBucket: Option[Long]): Option[Long] = {
    Option(bucketStore.get(service)).flatMap { buckets =>
      val relevant = sinceBucket match {
        case Some(since) => buckets.tailMap(since).values()
        case None        => buckets.values()
      }
      val all = relevant.asScala
      val cnt = all.map(_.durationCount.get()).sum
      if cnt == 0L then None else Some(all.map(_.durationSumMs.get()).sum / cnt)
    }
  }

  def recordFailure(service: String, error: String): Unit = recordFailureAt(service, error, clock.instant())

  def recordFailureAt(service: String, error: String, at: java.time.Instant): Unit = {
    val bucket = currentBucket(service, at)
    bucket.failures.incrementAndGet()
    if bucket.errors.size() < MaxErrorsPerBucket then { val _ = bucket.errors.add(error) }
    bucket.dirty.set(true)
    notifyListeners(service, bucket)
  }

  def history(service: String): Seq[BucketSnapshot] = {
    Option(bucketStore.get(service)).fold(Seq.empty[BucketSnapshot])(_.values().asScala.toSeq.map(_.snapshot))
  }

  def recentStatuses(service: String, limit: Int): Seq[String] =
    newestStated(service, limit).map { case (b, status) => if status == "green" && b.thin.get() then "thin" else status }
      .reverse   // walked newest-first; callers want oldest→newest

  def recentErrors(service: String, limit: Int): Seq[String] =
    newestStated(service, limit).flatMap { case (b, _) => b.errors.asScala }

  /** The `limit` newest of `service`'s buckets that saw any outcome, newest first, each with its status. */
  private def newestStated(service: String, limit: Int): List[(Bucket, String)] = {
    Option(bucketStore.get(service)).fold[List[(Bucket, String)]](Nil)(_.descendingMap().values().iterator().asScala
      .map(b => b -> BucketSnapshot(b.timestamp, b.successes.get(), b.failures.get(), b.zeroes.get(), Seq.empty, fallback = false, thin = false).status)
      .filter(_._2 != "empty")
      .take(limit)
      .toList)
  }

  /** Every service's counts summed over every bucket holding any moment at or after
   *  `cutoff` — what the Prometheus exposition needs, and nothing else.
   *
   *  "Holding any moment" includes the bucket the cutoff falls INSIDE, so a
   *  30-minute window spans 30 to 45 minutes of buckets and never less than it
   *  asks for. Keying the tail on the raw cutoff dropped that bucket whole the
   *  instant its start slipped past, so the window held 15 to 30 minutes and lost
   *  half its history at every quarter hour: during the 2026-09-24 Decodo outage
   *  that alone took UK's proxy failure ratio from 0.74 to 0.42 for one scrape and
   *  resolved ResidentialProxyFailing mid-outage for UK and US.
   *
   *  It exists because the obvious spelling (`services.map(s => s -> history(s))`)
   *  is the /uptime OOM again, on a hot path: `history` materialises all 96 of a
   *  service's slots INCLUDING each one's error strings, and the US registers one
   *  service per venue (5,031), so a scrape allocated ~484k `BucketSnapshot`s plus
   *  their error lists — every 30 seconds, forever, in the 768m heap that also
   *  holds the read model. That is what OOM-killed `web-us` repeatedly, and since
   *  `pekko.jvm-exit-on-fatal-error` exits rather than limps, a scrape of an
   *  operational endpoint took the public site down for a restart.
   *
   *  The window is applied in the SKIP-LIST, not after the fact: `tailMap` touches
   *  only the three slots a 30-minute window overlaps, and one small
   *  [[RecentTotals]] per service replaces 96 snapshots. Services with no bucket in
   *  the window still appear, at zero — a gauge that vanishes when a service goes
   *  quiet reads as "no data" to an alert that needs to see the zero. */
  def recentTotals(cutoff: Long): Seq[(String, RecentTotals)] =
    bucketStore.entrySet().asScala.toSeq.map { entry =>
      val recent = entry.getValue.tailMap(bucketTimestamp(cutoff), true).values().asScala
      entry.getKey -> RecentTotals(recent.map(_.successes.get()).sum, recent.map(_.failures.get()).sum, recent.map(_.zeroes.get()).sum)
    }

  def services: Set[String] = bucketStore.keySet().asScala.toSet

  // ── Per-service tags (generic per-row labels) ────────────────────────────────

  def tagService(service: String, tags: Set[String]): Boolean = serviceTags.tagService(service, tags)

  def serviceTagsSnapshot(): Map[String, Set[String]] = serviceTags.snapshot()

  private def currentBucket(service: String, at: java.time.Instant): Bucket = {
    val timestamp = bucketTimestamp(at.toEpochMilli)
    val buckets = bucketsOf(bucketStore, service)
    val bucket = bucketAt(buckets, timestamp)
    dropExpired(buckets, timestamp)
    bucket
  }

  // ── Batched writes ──────────────────────────────────────────────────────────

  /** Collect every bucket marked dirty since the last call, clearing the flag as
   *  we go, and snapshot its CUMULATIVE counts. `getAndSet(false)` BEFORE reading
   *  the counts means a record that lands mid-drain re-marks the bucket dirty, so
   *  it's caught next cycle rather than lost (worst case: written twice — `$set`
   *  is idempotent). Package-private so the flush cadence can be unit-tested
   *  without a Mongo round-trip. */
  private[services] def drainDirty(): Seq[BucketWrite] = {
    val out = Vector.newBuilder[BucketWrite]
    bucketStore.forEach { (service, buckets) =>
      buckets.values().forEach { b =>
        if b.dirty.getAndSet(false) then
          out += BucketWrite(service, b.timestamp,
            b.successes.get(), b.failures.get(), b.zeroes.get(),
            b.durationSumMs.get(), b.durationCount.get(),
            b.errors.asScala.toList, b.fallback.get(), b.thin.get())
      }
    }
    out.result()
  }

  /** Write every dirty bucket: [[tools.TickRun.Incomplete]] when a write failed — this flush's, or one of the last
   *  flush's whose failure only arrived since (a write is asynchronous; its failure lands after the flush returned). */
  private def flush(c: MongoCollection[Document]): tools.TickRun = {
    drainDirty().foreach(writeBucket(c, _))
    tools.TickRun.completedWhen(failedWrites.getAndSet(0) == 0)
  }

  /** Force a flush now (used on shutdown + in tests). No-op without Mongo. */
  private[services] def flushNow(): tools.TickRun = coll.fold(tools.TickRun.Completed)(flush)

  private def writeFailed(exception: Throwable): Unit = {
    failedWrites.incrementAndGet()
    logger.debug(s"Uptime Mongo write failed: ${exception.getMessage}")
  }

  // Best-effort: a Mongo write failure, a closed client's synchronous throw included, must never break the flusher
  // thread.
  private def writeBucket(c: MongoCollection[Document], bw: BucketWrite): Unit = tools.MongoDetachedWrite.start {
    c.updateOne(
      Filters.and(Filters.eq("service", bw.service), Filters.eq("bucket", new java.util.Date(bw.bucketTimestamp))),
      Updates.combine(
        Updates.set("successes", bw.successes),
        Updates.set("failures", bw.failures),
        Updates.set("zeroes", bw.zeroes),
        Updates.set("durationSumMs", bw.durationSumMs),
        Updates.set("durationCount", bw.durationCount),
        Updates.set("errors", bw.errors.asJava),
        Updates.set("fallback", bw.fallback),
        Updates.set("thin", bw.thin)
      ),
      new UpdateOptions().upsert(true)
    )
  }(writeFailed)

  private def notifyListeners(service: String, bucket: Bucket): Unit =
    if !listeners.isEmpty then {
      val snap = bucket.snapshot
      // one listener failing (a closed stream's) must not keep the rest from hearing, nor go unseen
      listeners.forEach { f =>
        try f(service, snap)
        catch { case NonFatal(exception) => logger.error(s"Uptime listener failed on $service's bucket: ${exception.getMessage}", exception) }
      }
    }

  /** Flush anything pending and stop the background scheduler. Idempotent; safe
   *  when nothing was started (no Mongo). */
  def close(): Unit = {
    val _ = flushNow() // a failed flush logs itself: nothing is left to retry it
    Option(scheduler.get()).foreach(e => Try(e.shutdown()))
  }
}

object UptimeMonitor {
  type BucketListener = (String, BucketSnapshot) => Unit

  /** The per-service 15-minute scrape-outcome buckets, shared by the worker (writer) and web (reader). */
  val Collection = "uptimeBuckets"

  /** The buckets, written `{w:1, j:false}` ([[tools.MongoWriteConcerns.Bookkeeping]]): a sample, so a crash losing the last
   *  unjournaled ones loses a few seconds of a bucket's counts. */
  def bucketCollection(db: MongoDatabase): MongoCollection[Document] =
    db.getCollection(Collection).withWriteConcern(tools.MongoWriteConcerns.Bookkeeping)

  val BucketDurationMs: Long = 15 * 60 * 1000L
  // Kept in lock-step with BucketDurationMs so the retained window stays 24h:
  // MaxBuckets * BucketDurationMs = 24h. The collection's TTL is one bucket
  // LONGER than this (see BucketTtlSeconds) so the oldest displayed slot survives.
  // It bounds both the in-memory cutoff and the /uptime timeline's slot count.
  val MaxBuckets: Int = 96
  // Persisted buckets live one slot (15 min) longer than the 24h display window
  // (MaxBuckets * BucketDurationMs). With a flat 24h TTL the OLDEST slot the
  // /uptime page renders can be deleted out from under it mid-window; the extra
  // bucket of margin keeps the full timeline populated. 24h15m = 87300s.
  val BucketTtlSeconds: Long = (MaxBuckets + 1).toLong * BucketDurationMs / 1000L
  val MaxErrorsPerBucket: Int = 10
  // Dirty buckets flush to Mongo this often (writer side).
  val FlushIntervalMs: Long = 10000L
  // The serving app re-reads the uptimeBuckets snapshot this often (reader side).
  val PollIntervalMs: Long = 10000L
  // The serving app re-reads uptimeServiceTags this often. Deliberately MUCH
  // slower than the bucket poll: `ServiceTags.load` is an UNFILTERED read of the whole
  // collection, which is no longer the handful of documents it was when it rode
  // the 10s poll — 2,687 tag documents for Poland alone (measured 2026-07-18),
  // i.e. ~8,640 reloads/day × 2,687 documents × 4 web machines, ~23M document
  // reads per day per instance for data that only changes when a cinema is
  // (re)tagged. Tags are static config, so a 5-minute cadence still surfaces a
  // newly tagged cinema well within the /uptime page's usefulness while cutting
  // that read volume 30×.
  val TagReloadIntervalMs: Long = 5 * 60 * 1000L
  // The poll only fetches buckets newer than this — older ones are frozen (writes
  // only ever hit the current slot) and were already loaded at boot. Must exceed
  // a slot + the final flush + slack for a poll delayed while the serving box is
  // under load: 3 slots (45 min) sits ~30 min past the freeze point. Bounds the
  // poll to the recent window instead of the full 24h history, so its cost stops
  // growing with retention (and with the scraper/cinema count behind it). Stays a
  // multiple of the slot, so the per-poll bucket count is flat regardless of size.
  val PollLookbackMs: Long = 3 * BucketDurationMs
  // Boot hydrate parameters. The fetch reads ~a full day of buckets in one go, so
  // give each attempt a generous budget (the old flat 10s timed out under deploy-
  // storm Mongo load, stranding the process with no history) and retry a few times
  // before giving up. Runs on a daemon thread — neither the timeout nor the
  // backoff blocks app start.
  val HydrateTimeout: FiniteDuration = 30.seconds
  val HydrateMaxAttempts: Int = 4
  val HydrateRetryBackoff: FiniteDuration = 2.seconds

  def bucketTimestamp(epochMs: Long): Long = epochMs - (epochMs % BucketDurationMs)

  /** service → (bucket timestamp → bucket): the in-memory state every cluster
   *  reads or writes. One instance per monitor (the composition root passes it), shared by
   *  reference with the [[UptimeSync]] that merges other processes' buckets into it. */
  type BucketStore = ConcurrentHashMap[String, ConcurrentSkipListMap[Long, Bucket]]

  private[services] def bucketsOf(store: BucketStore, service: String): ConcurrentSkipListMap[Long, Bucket] =
    store.computeIfAbsent(service, _ => new ConcurrentSkipListMap[Long, Bucket]())

  private[services] def bucketAt(buckets: ConcurrentSkipListMap[Long, Bucket], timestamp: Long): Bucket =
    buckets.computeIfAbsent(timestamp, t => Bucket(t))

  /** Forget the slots that fell out of the retained window as of `timestamp`. */
  private[services] def dropExpired(buckets: ConcurrentSkipListMap[Long, Bucket], timestamp: Long): Unit =
    buckets.headMap(timestamp - MaxBuckets * BucketDurationMs).clear()

  /** One recurring background job: what it is, how often it runs, and the work.
   *  Exists so the cadences are inspectable data rather than arguments buried in
   *  a `scheduleWithFixedDelay` call. */
  private[services] case class ScheduledJob(name: String, periodMs: Long, task: () => tools.TickRun)

  case class Bucket(timestamp: Long) {
    val successes = new AtomicInteger(0)
    val failures  = new AtomicInteger(0)
    // Calls that returned without error but empty-handed (a scrape that parsed
    // cleanly yet found zero screenings). Tracked apart from successes/failures
    // so the bucket can surface as a white "no screenings" bar.
    val zeroes    = new AtomicInteger(0)
    val errors    = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    // Timing of *successful* calls: total ms and how many were timed. Kept
    // separate from `successes` so untimed successes (e.g. browser img events)
    // don't skew the average toward zero.
    val durationSumMs = new AtomicLong(0L)
    val durationCount = new AtomicInteger(0)
    // Set by record*; cleared by the flusher. Coalesces a bucket's many records
    // into one Mongo write per flush interval.
    val dirty = new AtomicBoolean(false)
    // Sticky within the slot: set when at least one call in this bucket was
    // served via the Filmweb fallback (primary down / empty). The slot still
    // counts as a success (the user got showtimes), so `status` stays green —
    // this just lets the /uptime page mark the bar "served via Filmweb".
    val fallback = new AtomicBoolean(false)
    // Sticky within the slot, like `fallback`: set when a successful scrape in
    // this bucket held screenings but none in the near term. Status stays green;
    // /uptime marks the bar so a feed that kept one stray far-off slot shows.
    val thin = new AtomicBoolean(false)

    def snapshot: BucketSnapshot =
      BucketSnapshot(timestamp, successes.get(), failures.get(), zeroes.get(), errors.asScala.toSeq, fallback.get(), thin.get())
  }

  /** One service's counts over a time window — the whole of what the Prometheus
   *  exposition reads, deliberately without the error strings a [[BucketSnapshot]]
   *  carries. See [[UptimeMonitor.recentTotals]]. */
  case class RecentTotals(successes: Int, failures: Int, zeroes: Int)

  /** A bucket's cumulative counts captured for one flush. */
  case class BucketWrite(
    service: String, bucketTimestamp: Long,
    successes: Int, failures: Int, zeroes: Int,
    durationSumMs: Long, durationCount: Int,
    errors: List[String], fallback: Boolean, thin: Boolean
  )

  case class BucketSnapshot(timestamp: Long, successes: Int, failures: Int, zeroes: Int, errors: Seq[String],
                            fallback: Boolean, thin: Boolean) {
    // Precedence: a failure dominates (red/yellow); a real success means green
    // even alongside a zero-result call in the same slot; only when every
    // non-failed call came back empty does the slot read "zero" (white). An
    // untouched slot is "empty" (no data).
    def status: String =
      if successes + failures + zeroes == 0 then "empty"
      else if failures > 0 then (if successes > 0 || zeroes > 0 then "yellow" else "red")
      else if successes > 0 then "green"
      else "zero"
  }
}
