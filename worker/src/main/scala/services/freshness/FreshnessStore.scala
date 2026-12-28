package services.freshness

import java.time.Instant
import java.util.concurrent.ConcurrentHashMap

import scala.concurrent.duration.*
import scala.concurrent.{Await, Future, Promise}
import scala.util.Try

import com.mongodb.client.model.UpdateOptions
import org.mongodb.scala.bson.conversions.Bson
import org.mongodb.scala.model.{Filters, Indexes}
import org.mongodb.scala.{Document, MongoCollection, MongoDatabase, ObservableFuture, documentToUntypedDocument}
import play.api.Logging
import tools.KeysetScan
import models.FreshnessKind
import scala.util.control.NonFatal

/**
 * Records when each unit of network-touching work (a cinema scrape, a movie's
 * detail fetch, a rating refresh) last completed, keyed by a caller-chosen
 * string. A scheduler reads [[isFresh]] before enqueuing or doing work and skips
 * it when it was done inside the kind's TTL.
 *
 * The TTL/skip logic lives here as a default method so both the real store and
 * the test fake share it by construction — they differ only in *where* the
 * timestamps are kept. Keys are the canonical dedup strings the producers build,
 * e.g. `scrape|<cinema>`, `detail|<chain>|<documentId>`, `imdb|<documentId>`.
 */
trait FreshnessStore {
  /** When `key` was last marked fresh, or None if never. */
  def lastFetchedAt(key: String): Option[Instant]

  /** Record that the work behind `key` (of the given `kind`) just completed.
   *  Call only on SUCCESS, so a failed fetch stays stale and retries. */
  def markFresh(key: String, kind: FreshnessKind, at: Instant): Unit

  /** True when `key` was marked fresh within `kind`'s TTL — so the work may be
   *  skipped. A permanent kind (None TTL) is fresh whenever any timestamp
   *  exists; an unknown key is always stale. */
  final def isFresh(key: String, kind: FreshnessKind, now: Instant): Boolean =
    lastFetchedAt(key) match {
      case None => false
      case Some(t) =>
        Freshness.ttlFor(kind) match {
          case None      => true
          case Some(ttl) => t.isAfter(now.minusMillis(ttl.toMillis))
        }
    }

  /** Drop `key`'s stamp so the work behind it reads as STALE again and a
   *  re-enqueue is no longer deduped away by the freshness gate. Used when a row
   *  MERGE changed an enrichment's input fields (see
   *  [[services.movies.MergeRetrigger]]): the cached rating/id was computed for
   *  the pre-merge inputs, so it must be re-fetched even though the tmdbId-keyed
   *  stamp still looks fresh. Best-effort — never throws; a no-op for an unknown
   *  key. */
  def invalidate(key: String): Unit

  /** Completes once the mirror holds every persisted stamp of `kind` from a
   *  SUCCESSFUL load, so `isFresh(_, kind)` can't read a not-yet-loaded key as
   *  stale. A transient read failure/timeout is retried first — it does NOT signal
   *  ready against an empty mirror. A scheduler awaits this before its first tick,
   *  so a slow boot hydrate doesn't make every unit of work look stale and enqueue
   *  it all at once — the boot storm (see [[services.tasks.ScrapeReaper]]). Stores
   *  with nothing to load (in-memory, Mongo-less dev) are ready immediately. */
  def whenReady(@scala.annotation.unused kind: FreshnessKind): Future[Unit] = Future.unit

  /** Non-blocking form of [[whenReady]]: are `kind`'s stamps loaded into the
   *  mirror yet? A periodic reaper gates each scheduled tick on this so it never
   *  reads a not-yet-hydrated mirror as "everything stale" and re-enqueues the
   *  whole corpus on every boot. (ScrapeReaper instead *blocks* its first tick on
   *  `whenReady` — equivalent intent, but the non-scrape reapers tick-and-skip so
   *  the gate stays unit-testable without a held thread.) Derived, so impls only
   *  define the Future. */
  final def isReady(kind: FreshnessKind): Boolean = whenReady(kind).isCompleted

  /** Its rows by when each was last written, for the orphan sweep (`OrphanFilmStateSweep`). */
  def retention: tools.StampedRows = tools.StampedRows.Unswept

  def close(): Unit = ()
}

/** In-memory `FreshnessStore` for tests and Mongo-less local dev: each stamp kept as [[MongoFreshnessStore]] stores it,
 *  written to BSON and read back. */
open class InMemoryFreshnessStore extends FreshnessStore {
  private val stamps = new ConcurrentHashMap[String, Instant]()
  override def lastFetchedAt(key: String): Option[Instant] = Option(stamps.get(key))
  override def markFresh(key: String, kind: FreshnessKind, at: Instant): Unit = {
    val stored = tools.BsonRoundTrip(org.mongodb.scala.bson.collection.immutable.Document("_id" -> key) ++ MongoFreshnessStore.encode(kind, at))
    MongoFreshnessStore.stampOf(stored).foreach { case (k, stamp) => stamps.put(k, stamp) }
  }
  override def invalidate(key: String): Unit = { stamps.remove(key); () }
  override def retention: tools.StampedRows = tools.StampedRows.inMap(stamps)(identity)
}

/**
 * Mongo-backed `FreshnessStore`, collection `freshness` with documents
 * `{ _id: <key>, kind: <label>, lastFetchedAt: ISODate }`.
 *
 * Reads are served from an in-memory mirror, not Mongo: the enrichment reaper
 * checks freshness for every cached row × every rating kind on each tick, which
 * would otherwise be hundreds of `findOne`s per tick. The mirror is hydrated
 * once at boot (in a daemon thread, the `UptimeMonitor` idiom) and kept current
 * by `markFresh` writing through to both the map and Mongo. Persisting to Mongo
 * means a worker restart doesn't forget what was fresh and re-fetch everything.
 *
 * Single-writer by design (one worker process). A `null` db disables
 * persistence — the mirror still works, it just doesn't survive a restart.
 */
class MongoFreshnessStore(
  db:               Option[MongoDatabase] = None,
  // Page size for the keyset-paged boot hydrate; injectable so tests force multiple pages.
  hydrateBatchSize: Int = 2000,
  // The wait between failed scrape-phase hydrate attempts: the root's `sleep`.
  sleep:            FiniteDuration => Unit
) extends FreshnessStore with Logging {
  private val IndexTimeout = 10.seconds
  private val ScrapeHydrateTimeout = 15.seconds
  private val EnrichmentHydrateTimeout = 60.seconds
  private val mirror = new StampMirror
  // Relaxed `{w:1, j:false}` like the task queue: freshness stamps are a cache
  // (a lost write just means a redundant re-fetch later), so the journal/majority
  // wait per stamp is wasted cost on the shared-cpu Mongo. Reuse the queue's concern.
  private val coll: Option[MongoCollection[Document]] =
    db.map(_.getCollection("freshness").withWriteConcern(tools.MongoWriteConcerns.Bookkeeping))

  // Signals that the scrape stamps are in the mirror. The ScrapeReaper awaits this
  // before its first tick, so a cinema is never read as stale merely because the
  // boot hydrate hasn't reached its stamp yet. Completed by the scrape phase of
  // `hydrate`, or immediately when there's nothing to load (Mongo-less dev).
  private val scrapeReady = Promise[Unit]()
  // The rest-phase signal (everything that ISN'T a scrape stamp — detail + rating
  // stamps), completed once `loadRest` has run. The DetailReaper / EnrichmentReaper
  // gate on this: those stamps hydrate AFTER the scrape phase, so without the gate
  // their first post-deploy tick reads an empty mirror as "every detail/rating
  // stale" and re-enqueues the whole corpus (each cascading downstream) on EVERY
  // boot — the recurring per-deploy `EnrichDetails`/rating spike.
  private val restReady = Promise[Unit]()

  coll match {
    case Some(c) =>
      tools.OffThreadInit.start("freshness-init")(hydrate(c))
    case None =>
      mirror.hydrated()
      val _ = scrapeReady.trySuccess(())
      val _ = restReady.trySuccess(())
  }

  override def whenReady(kind: FreshnessKind): Future[Unit] = kind match {
    case FreshnessKind.CinemaScrape => scrapeReady.future
    case _                          => restReady.future
  }

  override def lastFetchedAt(key: String): Option[Instant] = mirror.get(key)

  override def retention: tools.StampedRows = {
    val held = tools.StampedRows.inMap(mirror.stamps)(identity)
    coll.fold(held)(c => tools.StampedRows.mirrored(tools.StampedRows.inMongo(c, "lastFetchedAt"), held))
  }

  override def markFresh(key: String, kind: FreshnessKind, at: Instant): Unit = {
    mirror.put(key, at)
    coll.foreach { c =>
      // Best-effort, fire-and-forget: a write failure must never break the
      // caller's work loop. The mirror already has the value; the next restart
      // just won't see this stamp. Synchronous build at .subscribe can throw on
      // a closed client (shutdown race), so wrap in Try like UptimeMonitor.
      Try {
        c.updateOne(
          Filters.eq("_id", key),
          tools.MongoUpdates.setEach(MongoFreshnessStore.encode(kind, at)),
          new UpdateOptions().upsert(true)
        ).subscribe(
          (_: org.mongodb.scala.result.UpdateResult) => (),
          (exception: Throwable) => logger.debug(s"Freshness write failed for $key: ${exception.getMessage}")
        )
      }.recover { case NonFatal(exception) => logger.debug(s"Freshness write failed for $key: ${exception.getMessage}") }
    }
  }

  override def invalidate(key: String): Unit = {
    mirror.remove(key)
    coll.foreach { c =>
      // Fire-and-forget like markFresh: the mirror is already cleared, so even if
      // the Mongo delete is lost the next restart just re-hydrates a stale stamp
      // that the merge will invalidate again. Never break the caller's loop.
      Try {
        c.deleteOne(Filters.eq("_id", key)).subscribe(
          (_: org.mongodb.scala.result.DeleteResult) => (),
          (exception: Throwable) => logger.debug(s"Freshness invalidate failed for $key: ${exception.getMessage}")
        )
      }.recover { case NonFatal(exception) => logger.debug(s"Freshness invalidate failed for $key: ${exception.getMessage}") }
    }
  }

  // Hydrate in two phases. The whole `freshness` collection is the ~300 scrape
  // stamps plus thousands of detail/rating stamps (one per film per source), and
  // a single-cursor read of all of it brushes a multi-second deadline as the
  // corpus grows. The ScrapeReaper only needs the scrape stamps, so load THOSE
  // first as a small filtered query and signal `scrapeReady` the moment they
  // land; the rest hydrates afterwards, off the boot-storm critical path.
  private def hydrate(c: MongoCollection[Document]): Unit = {
    // Ensure the compound index the phased hydrate pages on. Without it,
    // `find({kind}).sort(_id).limit` filters `kind` post-fetch behind an `_id`
    // IXSCAN — measured 15,119 docs examined to return 306 (49:1), a COLLSCAN in
    // an IXSCAN costume paid on EVERY boot. `{kind:1, _id:1}` covers filter +
    // `_id`-range keyset + sort. Best-effort: a create failure just leaves the
    // slow path, never blocks the hydrate.
    val _ = Try(Await.result(
      c.createIndex(Indexes.compoundIndex(Indexes.ascending("kind"), Indexes.ascending("_id"))).toFuture(),
      IndexTimeout
    )).map(_ => ()).recover { case NonFatal(exception) => logger.error(s"Freshness index create failed: ${exception.getMessage}") }
    val scrapeLabel = FreshnessKind.CinemaScrape.label
    try MongoFreshnessStore.hydrateInPhases(
      loadScrape  = () => hydrateInto(c, Filters.eq("kind", scrapeLabel), ScrapeHydrateTimeout, "scrape"),
      scrapeReady = scrapeReady,
      loadRest    = () => { val _ = hydrateInto(c, Filters.ne("kind", scrapeLabel), EnrichmentHydrateTimeout, "enrichment") }, // the hydrate logs a partial load itself
      restReady   = restReady,
      sleep       = sleep
    )
    finally mirror.hydrated()
  }

  /** Load the stamps matching `filter` into the mirror. Returns true only if the
   *  read COMPLETED (cursor exhausted) — matching nothing still counts, that's a
   *  genuine empty result. Returns false if it timed out or failed, which the
   *  caller retries rather than treating the empty mirror as authoritative. */
  private def hydrateInto(c: MongoCollection[Document], filter: Bson, timeout: FiniteDuration, label: String): Boolean = {
    // Keyset-paged, NOT one unbounded `find(filter).toFuture()`: the enrichment phase is
    // one stamp per film per source (~13k and growing with the corpus) and a single cursor
    // over it brushes the timeout / can StackOverflow the async driver as it grows (Sentry
    // KINOWO-19, the same class that emptied the read-model boot seed). Each page is a bounded
    // `find(filter AND _id > last).sort(_id).limit`. Completed-or-not maps onto the old return.
    var count = 0
    val complete = KeysetScan.scan[Document](
      label          = s"FreshnessStore $label hydrate",
      paging = tools.MongoReplies.Paging(hydrateBatchSize, 3, 500),
      keyOf          = _.getString("_id"),
      fetchPage      = (afterId, limit) => Await.result(KeysetScan.page(c, filter, afterId, limit, tools.MongoReplies.Default).toFuture(), timeout),
      onIncomplete   = exception => logger.warn(s"Freshness $label hydrate keyset scan failed: ${exception.getMessage}")
    )(batch => batch.foreach(document => MongoFreshnessStore.stampOf(document).foreach { case (key, at) => mirror.hydrate(key, at); count += 1 }))
    if count > 0 then logger.info(s"Hydrated $count $label freshness stamp(s) from Mongo.")
    complete.isComplete
  }
}

/** [[MongoFreshnessStore]]'s in-memory stamps, filled by the boot hydrate in the background while the
 *  worker already writes them. A stamp the worker writes or drops during the hydrate is newer than the
 *  Mongo page the hydrate reads, so the hydrate never overwrites it: a key a merge invalidated stays
 *  stale, and a fresh stamp is not rolled back to the one Mongo held before it. */
private[freshness] final class StampMirror {
  val stamps = new ConcurrentHashMap[String, Instant]()
  private val written = ConcurrentHashMap.newKeySet[String]()
  private val hydrating = new java.util.concurrent.atomic.AtomicBoolean(true)

  def get(key: String): Option[Instant] = Option(stamps.get(key))

  def put(key: String, at: Instant): Unit = { noteWrite(key); stamps.put(key, at); () }

  def remove(key: String): Unit = { noteWrite(key); stamps.remove(key); () }

  /** A stamp read by the hydrate: kept unless the worker wrote or dropped `key` since the hydrate began.
   *  The check and the put are one atomic step on the key, so a write racing it either lands after it
   *  (and wins) or is seen by it. */
  def hydrate(key: String, at: Instant): Unit = {
    stamps.compute(key, (k, current) => if written.contains(k) then current else at)
    ()
  }

  /** The hydrate is over: the worker's writes need no tracking any more. */
  def hydrated(): Unit = { hydrating.set(false); written.clear() }

  /** How many keys the worker has written during the hydrate. */
  def writtenDuringHydrate: Int = written.size

  // Noted BEFORE the write, so a hydrate of the key that runs after it sees the note.
  private def noteWrite(key: String): Unit = if hydrating.get then { written.add(key); () }
}

object MongoFreshnessStore {
  /** A stamp's stored fields, `_id` aside. */
  def encode(kind: FreshnessKind, at: Instant): org.mongodb.scala.bson.collection.immutable.Document =
    org.mongodb.scala.bson.collection.immutable.Document("kind" -> kind.label, "lastFetchedAt" -> new java.util.Date(at.toEpochMilli))

  /** The key and stamp a stored document holds, if whole. */
  def stampOf(document: org.mongodb.scala.Document): Option[(String, Instant)] =
    for
      key  <- document.get("_id").filter(_.isString).map(_.asString.getValue)
      date <- document.get("lastFetchedAt").filter(_.isDateTime).map(_.asDateTime.getValue)
    yield key -> Instant.ofEpochMilli(date)

  /** Boot hydrate in two phases. Load the scrape stamps (`loadScrape`, returning
   *  true once the read SUCCEEDS), then signal `scrapeReady` so the
   *  [[services.tasks.ScrapeReaper]] can start, then load the rest of the corpus
   *  (`loadRest`) off the critical path.
   *
   *  A failed/timed-out scrape read is RETRIED up to `maxScrapeAttempts` (sleeping
   *  [[ScrapeRetryDelay]] between) before readiness is signalled. This is the boot-storm
   *  fix: previously a single attempt signalled ready even when it timed out,
   *  handing the reaper an EMPTY mirror — it then saw every cinema as stale and
   *  re-scraped all ~300, which throttled the shared CPU and Mongo so the NEXT
   *  restart's hydrate was slower still, storming again (the stacked-restart
   *  amplification). Retrying past a transient Mongo slowdown keeps readiness
   *  withheld so the reaper holds its ticks instead of storming.
   *
   *  Readiness still completes once the budget is spent even if every attempt
   *  failed — a bounded last-resort fail-open, so a genuinely-down Mongo can't
   *  wedge scraping forever (the reaper's per-tick cap bounds any residual burst) —
   *  and `loadRest` always runs. `sleep` is injectable so tests don't block. Pure
   *  orchestration so the retry/ordering is testable without a live Mongo. */
  private val logger = play.api.Logger(classOf[MongoFreshnessStore])

  /** One scrape-stamp load: whether it completed; one that threw is logged at WARN and retried by the caller. */
  private def scrapeLoaded(loadScrape: () => Boolean, attempt: Int): Boolean =
    tools.WarnedRead.option(logger, s"Freshness scrape hydrate (attempt $attempt)")(loadScrape()).getOrElse(false)

  /** The wait between two scrape-stamp loads. */
  private val ScrapeRetryDelay: FiniteDuration = 5.seconds

  def hydrateInPhases(
    loadScrape:        () => Boolean,
    scrapeReady:       Promise[Unit],
    loadRest:          () => Unit,
    // Completed once `loadRest` has run, gating the detail/rating reapers the way
    // `scrapeReady` gates the ScrapeReaper. Defaulted so the existing scrape-phase
    // tests that don't care about it stay terse; production always wires it.
    restReady:         Promise[Unit] = Promise[Unit](),
    maxScrapeAttempts: Int = 5,
    sleep:             FiniteDuration => Unit
  ): Unit =
    try {
      @scala.annotation.tailrec
      def loadFrom(attempt: Int): Unit =
        if !scrapeLoaded(loadScrape, attempt) && attempt < maxScrapeAttempts then { sleep(ScrapeRetryDelay); loadFrom(attempt + 1) }
      loadFrom(1)
    } finally { val _ = scrapeReady.trySuccess(()); try loadRest() finally { val _ = restReady.trySuccess(()) } }
}
