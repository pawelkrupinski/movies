package services.tasks

import java.time.Instant

import scala.concurrent.duration.FiniteDuration

/** One active chunked-scrape run for a cinema (keyed by cinema displayName). */
case class ChunkRun(cinema: String, runId: ChunkRunId, expectedKeys: Seq[String], createdAt: Instant) {
  def isStale(now: Instant, staleAfter: FiniteDuration): Boolean =
    createdAt.isBefore(now.minusMillis(staleAfter.toMillis))
}

/** One chunk's stored parse: whether every page of it read, and which attempt of the
 *  chunk's task read it. Slice and completeness travel in ONE write, so no reduce can
 *  see one without the other. */
case class StoredChunk(valueJson: String, complete: Boolean, attempt: Int = 0) {
  /** Whether this may replace `stored`, the rule both stores apply: never when a LATER
   *  attempt stored it. A stalled attempt whose lease expired can land after its retry
   *  did, and its partial slice must not overwrite the retry's whole one. */
  def replaces(stored: StoredChunk): Boolean = attempt >= stored.attempt
}

/**
 * Coordination + partial-data store for chunked scrapes. Two jobs:
 *
 *  - A per-cinema MUTEX + generation token. `startRun` atomically refuses to
 *    start a second run while one is active and not stale, stamping a unique
 *    `runId`. Every chunk/reduce task carries that runId and is dropped when it
 *    no longer matches `activeRun`, so an overlapping or superseding re-scrape
 *    can never mix data or double-publish — the conflict-prevention requirement.
 *  - Durable partial results. Each chunk's slice is stored under
 *    `(cinema, runId, key)`, so a retried/redelivered chunk is idempotent and the
 *    reduce reads whatever has landed (incl. a partial set on timeout).
 *
 * Two implementations share this contract: [[MongoChunkScrapeStore]] (durable,
 * multi-instance-safe) and [[InMemoryChunkScrapeStore]] (tests / Mongo-less dev
 * + the deterministic fixture harness).
 *
 * MULTIPLE WORKER INSTANCES + RESTARTS. All run/chunk state lives HERE (shared
 * Mongo in prod), never in instance memory — so neither "duplicate the data on
 * each instance" nor a designated single-manager instance is needed; any
 * instance can fetch any chunk and write its slice, and any instance can reduce.
 * The guarantees:
 *   - One logical run per cinema: `startRun`'s atomic `_id = cinema` upsert means
 *     only one instance's run wins, even if several plan at once.
 *   - One processor per chunk: the [[TaskQueue]] hands each `ScrapeChunk` task to
 *     exactly one instance (atomic claim); a crashed holder's lease is reaped and
 *     the task re-claimed elsewhere — the already-stored slices persist here, so
 *     no work is redone beyond the in-flight chunk.
 *   - One publish per run: the reduce task is dedup'd in the queue, and whichever
 *     instance finishes the last chunk (reading this shared store) enqueues it; a
 *     completion seen by no instance (split across instances, or lost to a
 *     restart) is recovered by the `ChunkScrapeReaper`: at the run's deadline, or by
 *     its boot / cluster-claimed hourly sweep when the process holding it died.
 *   - Restart-safe: an instance dying mid-run loses nothing — the run doc + landed
 *     slices + queued chunk tasks all survive here; a surviving (or rebooted)
 *     instance's coordinator/reaper drives the run to its reduce, or partial-reduces
 *     it once abandoned. Freshness is marked only at reduce, so a fully-lost run is
 *     simply re-scraped after the scrape TTL.
 */
trait ChunkScrapeStore {
  /** Start a run for `cinema` over `expectedKeys`, returning its fresh runId —
   *  UNLESS an active, non-stale run already exists (then None: one run at a
   *  time). A stale (abandoned) active run is superseded by the new one. */
  def startRun(cinema: String, expectedKeys: Seq[String], now: Instant, staleAfter: FiniteDuration): Option[ChunkRunId]

  /** The cinema's current active run, if any. Like every read here, THROWS when the
   *  store cannot be read: "no run" and "no chunks" are answers callers act on. */
  def activeRun(cinema: String): Option[ChunkRun]

  /** Store (idempotently) one chunk's slice. A no-op if the run is no longer the
   *  cinema's active run, or when a later attempt already stored the key
   *  ([[StoredChunk.replaces]]). THROWS when the write fails: a chunk or marker that
   *  silently never landed would let the run reduce as if it had. */
  def storeChunk(cinema: String, runId: ChunkRunId, key: String, chunk: StoredChunk, now: Instant): Unit

  /** The chunk keys stored so far for the run. */
  def storedKeys(cinema: String, runId: ChunkRunId): Set[String]

  /** key -> stored slice for every stored chunk of the run. */
  def loadChunks(cinema: String, runId: ChunkRunId): Map[String, StoredChunk]

  /** Every active run — for the backstop reaper to check completeness/staleness. */
  def activeRuns(): Seq[ChunkRun]

  /** Finish the run: drop its chunk slices and clear the active marker. A no-op
   *  unless `runId` is still the cinema's active run. */
  def completeRun(cinema: String, runId: ChunkRunId): Unit

  /** Mark run `runId` as planned from an INCOMPLETE walk: a day the plan could not probe may hold films no
   *  chunk will read, so the run must not reduce as the whole listing. A run whose marker never landed
   *  would, so it is completed (abandoned) instead and the failure raised: the venue stays due and the
   *  next scrape plans afresh. */
  final def markPlanIncomplete(cinema: String, runId: ChunkRunId, now: Instant): Unit =
    try storeChunk(cinema, runId, ChunkScrapeKeys.PlanIncomplete,
      StoredChunk(services.cinemas.common.CinemaMovieJson.encode(Nil), complete = false), now)
    catch {
      case e: Exception =>
        try completeRun(cinema, runId) catch { case abandonFailed: Exception => e.addSuppressed(abandonFailed) }
        throw e
    }
}

/**
 * In-memory `ChunkScrapeStore` for tests, Mongo-less dev, and the deterministic
 * fixture harness. Mirrors [[MongoChunkScrapeStore]]'s semantics; each cinema's run is one immutable value, changed
 * atomically under its key (`compute`), as the Mongo store changes one run document at a time.
 * runIds are a per-store counter (deterministic for tests);
 * the Mongo store uses UUIDs. Each run and chunk is kept as the Mongo store writes it,
 * to BSON and read back.
 */
open class InMemoryChunkScrapeStore extends ChunkScrapeStore {
  private case class State(run: ChunkRun, chunks: Map[String, StoredChunk])
  private val byCinema = new java.util.concurrent.ConcurrentHashMap[String, State]()
  private val counter  = new java.util.concurrent.atomic.AtomicLong(0L)

  def startRun(cinema: String, expectedKeys: Seq[String], now: Instant, staleAfter: FiniteDuration): Option[ChunkRunId] = {
    var started = Option.empty[ChunkRunId]
    byCinema.compute(cinema, (_, had) =>
      if Option(had).exists(!_.run.isStale(now, staleAfter)) then had
      else {
        val runId = ChunkRunId(s"$cinema#${counter.incrementAndGet()}")
        started = Some(runId)
        State(MongoChunkScrapeStore.toRun(tools.BsonRoundTrip(MongoChunkScrapeStore.runDoc(cinema, runId, expectedKeys, now))), Map.empty)
      })
    started
  }

  def activeRun(cinema: String): Option[ChunkRun] = Option(byCinema.get(cinema)).map(_.run)

  def storeChunk(cinema: String, runId: ChunkRunId, key: String, chunk: StoredChunk, now: Instant): Unit = {
    byCinema.computeIfPresent(cinema, (_, st) =>
      if st.run.runId == runId && st.chunks.get(key).forall(chunk.replaces) then
        st.copy(chunks = st.chunks.updated(key,
          MongoChunkScrapeStore.toChunk(tools.BsonRoundTrip(MongoChunkScrapeStore.chunkDoc(cinema, runId, key, chunk, now)))))
      else st)
    ()
  }

  def storedKeys(cinema: String, runId: ChunkRunId): Set[String] = loadChunks(cinema, runId).keySet

  def loadChunks(cinema: String, runId: ChunkRunId): Map[String, StoredChunk] =
    Option(byCinema.get(cinema)).filter(_.run.runId == runId).map(_.chunks).getOrElse(Map.empty)

  def activeRuns(): Seq[ChunkRun] = { import scala.jdk.CollectionConverters.*; byCinema.values.asScala.map(_.run).toVector }

  def completeRun(cinema: String, runId: ChunkRunId): Unit = {
    byCinema.computeIfPresent(cinema, (_, st) => if st.run.runId == runId then null else st)
    ()
  }
}
