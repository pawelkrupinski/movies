package services

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try

import org.mongodb.scala.bson.conversions.Bson
import org.mongodb.scala.model.Filters
import org.mongodb.scala.{Document, MongoCollection, ObservableFuture, documentToUntypedDocument}
import play.api.Logging
import tools.RetryWithBackoff

/** The cross-process half of [[UptimeMonitor]]: what a process READS from
 *  `uptimeBuckets` — the boot `hydrate` of the display window and, on the
 *  serving app, the bounded `poll` that merges buckets OTHER processes (the
 *  worker) wrote. Both write into the monitor's own bucket store, which is why
 *  it is handed in by reference rather than owned here: `recordSuccess` and a
 *  polled worker bucket must land in the same map the query API reads.
 *
 *  `notifyListeners` is the monitor's listener fan-out, so a merged external bucket
 *  reaches the /uptime SSE exactly like a local record does. */
private[services] final class UptimeSync(
  buckets: UptimeMonitor.BucketStore,
  notifyListeners: (String, UptimeMonitor.Bucket) => Unit,
  clock: java.time.Clock,
  // The wait between the boot hydrate's attempts.
  sleep: Long => Unit
) extends Logging {
  import UptimeMonitor._
  import UptimeSync._

  /** Read the recently-changeable `uptimeBuckets` and merge them in. One bounded
   *  query per interval — cost scales with the number of services in the window,
   *  not with the full 24h of retained history. [[tools.TickRun.Incomplete]] when the read failed (logged). */
  def poll(c: MongoCollection[Document]): tools.TickRun = Try {
    val documents = Await.result(c.find(pollFilter(clock.millis())).batchSize(tools.MongoReplies.Default).toFuture(), 10.seconds)
    // Don't clobber a bucket this process has un-flushed local changes for (its own recorded services, e.g. web's
    // OAuth fetches) — the next flush will reconcile it. External (worker) buckets are never locally dirty.
    documents.flatMap(storedBucket).filterNot(locallyDirty).foreach { stored =>
      applyExternalUpdate(stored.service, stored.at, stored.successes, stored.failures, stored.zeroes,
        stored.durationSumMs, stored.durationCount, stored.errors, stored.fallback, stored.thin)
    }
  }.fold(exception => { logger.warn(s"Uptime poll failed: ${exception.getMessage}"); tools.TickRun.Incomplete },
    _ => tools.TickRun.Completed)

  /** Load the retained display window into the in-memory map at boot. The fetch
   *  is wrapped in `RetryWithBackoff`: a single 10s timeout used to STRAND the
   *  process with no history (the /uptime page then showed only the ~poll window,
   *  not the full 24h) whenever Mongo was briefly slow at boot — e.g. during a
   *  deploy storm. A transient slowdown must not be permanent, so retry with a
   *  generous per-attempt timeout before giving up. Runs on a daemon thread, so
   *  neither the timeout nor the backoff blocks app start, and records arriving
   *  mid-hydrate merge additively. Only the FETCH retries — the merge runs once on
   *  the materialised documents, so a retry can't double-count via `addAndGet`. */
  def hydrate(c: MongoCollection[Document]): Unit = Try {
    val documents = RetryWithBackoff("Uptime hydrate", maxAttempts = HydrateMaxAttempts, initialBackoff = HydrateRetryBackoff, sleep = sleep) {
      Await.result(c.find(hydrateFilter(clock.millis())).batchSize(tools.MongoReplies.Default).toFuture(), HydrateTimeout)
    }
    val stored = documents.flatMap(storedBucket)
    stored.foreach(added)
    if (stored.nonEmpty) logger.info(s"Hydrated ${stored.size} uptime bucket(s) from Mongo.")
  }.failed.foreach(exception => logger.error(s"Uptime hydrate failed after $HydrateMaxAttempts attempts: ${exception.getMessage}"))

  /** Whether this process holds un-flushed local changes to `stored`'s bucket. */
  private def locallyDirty(stored: StoredBucket): Boolean =
    Option(buckets.get(stored.service)).flatMap(b => Option(b.get(bucketTimestamp(stored.at)))).exists(_.dirty.get())

  /** A stored bucket ADDED to this process's own: the boot hydrate merges additively, so records arriving mid-hydrate
   *  are kept. */
  private def added(stored: StoredBucket): Unit = {
    val bucket = bucketAt(bucketsOf(buckets, stored.service), bucketTimestamp(stored.at))
    bucket.successes.addAndGet(stored.successes)
    bucket.failures.addAndGet(stored.failures)
    bucket.zeroes.addAndGet(stored.zeroes)
    bucket.durationSumMs.addAndGet(stored.durationSumMs)
    bucket.durationCount.addAndGet(stored.durationCount)
    stored.errors.take(MaxErrorsPerBucket).foreach(bucket.errors.add)
    if (stored.fallback) bucket.fallback.set(true)
    if (stored.thin) bucket.thin.set(true)
  }

  /** Merge a bucket post-image that originated in another process (the worker),
   *  read by the poller. The snapshot carries the CUMULATIVE totals for that
   *  service+bucket, so we SET rather than add — re-applying the same snapshot
   *  (every poll re-reads it) is idempotent. Listeners fire only when something
   *  actually changed, so an unchanged poll doesn't spam the /uptime SSE. */
  def applyExternalUpdate(
    service: String, rawTimestamp: Long,
    successes: Int, failures: Int, zeroes: Int,
    durationSumMs: Long, durationCount: Int,
    errors: Seq[String], fallback: Boolean = false, thin: Boolean = false
  ): Unit = {
    val timestamp = bucketTimestamp(rawTimestamp)
    val serviceBuckets = bucketsOf(buckets, service)
    val bucket = bucketAt(serviceBuckets, timestamp)
    val cappedErrors = errors.take(MaxErrorsPerBucket)
    val changed =
      bucket.successes.get() != successes ||
      bucket.failures.get() != failures ||
      bucket.zeroes.get() != zeroes ||
      bucket.durationSumMs.get() != durationSumMs ||
      bucket.durationCount.get() != durationCount ||
      bucket.errors.asScala.toSeq != cappedErrors ||
      bucket.fallback.get() != fallback ||
      bucket.thin.get() != thin
    bucket.successes.set(successes)
    bucket.failures.set(failures)
    bucket.zeroes.set(zeroes)
    bucket.durationSumMs.set(durationSumMs)
    bucket.durationCount.set(durationCount)
    bucket.fallback.set(fallback)
    bucket.thin.set(thin)
    bucket.errors.clear()
    cappedErrors.foreach(bucket.errors.add)
    dropExpired(serviceBuckets, timestamp)
    if (changed) notifyListeners(service, bucket)
  }
}

private[services] object UptimeSync {
  import UptimeMonitor._

  /** One `uptimeBuckets` document as read: its service, its bucket's raw time and its cumulative counts. */
  final case class StoredBucket(service: String, at: Long, successes: Int, failures: Int, zeroes: Int, durationSumMs: Long,
                                durationCount: Int, errors: Seq[String], fallback: Boolean, thin: Boolean)

  /** `document` read as a [[StoredBucket]]: None without a service or a bucket time. */
  def storedBucket(document: Document): Option[StoredBucket] =
    for {
      service    <- Option(document.getString("service"))
      bucketDate <- Option(document.getDate("bucket"))
    } yield StoredBucket(service, bucketDate.getTime,
      document.getInteger("successes", 0),
      document.getInteger("failures", 0),
      document.getInteger("zeroes", 0),
      tools.BsonField.of(document.get("durationSumMs").map(_.asNumber().longValue())).flatten.getOrElse(0L),
      document.getInteger("durationCount", 0),
      tools.BsonField.of(document.getList("errors", classOf[String])).fold(Seq.empty[String])(_.asScala.toSeq),
      flag(document, "fallback"),
      flag(document, "thin"))

  /** A bucket's optional boolean marker (`fallback`, `thin`): false when the
   *  document predates the field. */
  private def flag(document: Document, field: String): Boolean =
    tools.BsonField.of(document.getBoolean(field, false)).exists(identity)

  /** The poll only needs buckets that can still change. Writes only ever land in
   *  the CURRENT 15-min slot (see `UptimeMonitor.currentBucket`), so a bucket is
   *  frozen once its slot closes and its final cumulative count flushes — within
   *  `BucketDurationMs + FlushIntervalMs` of the slot start. Everything older was
   *  already loaded by the boot `hydrate` and never changes again, so re-reading
   *  it every interval is pure waste (it dominated the serving box's CPU once the
   *  scraper count — hence the collection — grew). Bound the poll to a generous
   *  recent window; `PollLookbackMs` carries the margin rationale. The
   *  `{bucket: {$gte}}` range is served by the existing `{bucket:1}` TTL index. */
  def pollFilter(nowMs: Long): Bson =
    Filters.gte("bucket", new java.util.Date(nowMs - PollLookbackMs))

  /** The hydrate only needs the buckets the /uptime page actually renders — the
   *  most recent `MaxBuckets` slots. Bounding to that window (a) skips older documents
   *  that linger inside the TTL margin but never display, and (b) rides the
   *  `{bucket:1}` index instead of a full collection scan. */
  def hydrateFilter(nowMs: Long): Bson =
    Filters.gte("bucket", new java.util.Date(bucketTimestamp(nowMs) - MaxBuckets.toLong * BucketDurationMs))
}
