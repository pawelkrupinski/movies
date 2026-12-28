package services.movies

import java.time.Instant

import com.mongodb.WriteConcern
import models.{CacheKey, FilmId, MovieRecord, StoredMovieRecord}
import services.evidence.LatestTitleYear
import services.titles.TitleNormalizer

/**
 * MongoDB-backed `MovieRepository`. Persists records to the `movies` collection.
 *
 * When `MONGODB_URI` is unset the repository silently no-ops — local dev / tests
 * without Mongo connectivity keep working off the in-memory cache only.
 *
 * The driver uses Reactive Streams, but the enrichment pipeline is a single
 * daemon worker so we use the blocking `.toFuture()` form throughout.
 *
 * Round-tripping happens through mongo-scala-driver's case-class codec
 * macros — see `MovieCodecs.registry` for the wiring and `StoredMovieDto`
 * for the storage-shape DTO. The collection is typed `[StoredMovieDto]`,
 * so reads and writes carry the case class directly; the small
 * `fromDomain`/`toDomain` helpers bridge the `Map[Source, SourceData]`
 * domain shape and the `Map[String, SourceData]` storage shape.
 *
 * Built by [[MongoMovies]] from the store's configuration (its constructor documents each knob).
 *
 * Lifecycle: caller (`AppLoader`) registers a shutdown hook that calls
 * `close()` — the class doesn't self-register.
 */
open class MongoMovieRepository(
  // The read half (corpus scans, indexed lookups) and the write half (upsert, update, delete), built from the store's
  // configuration by [[MongoMovies]] — the one place that knows how the pieces are wired.
  reads:  MongoMovieReads,
  writes: MongoMovieWrites,
  // The side collections: their presence turns the split on (see [[MongoMovies]]), and the stranded-row sweep reaches them.
  screenings: Option[ScreeningsRepository],
  slots:      Option[SlotsRepository],
  // The country whose rules derive a row's `_id` (`sanitize(title)|year`). The
  // document id IS the row's identity, so a repository writing under another
  // country's rules would split or collide rows. REQUIRED, not defaulted: this is
  // a production persistence path, and a silent fallback here is the 2026 incident.
  override val normalizer: TitleNormalizer,
  // What the owner of the connection has run when the store closes: the client itself is the composition root's
  // `MongoConnection`'s, never this store's, so there is nothing of its own to release.
  onClose: () => Unit
) extends MovieRepository with KeyAddressedMovieWrites {

  override def hasScreenings: Boolean = screenings.isDefined
  override def hasSlots:       Boolean = slots.isDefined

  /** The film's slots at `cinemas`, read from those venues alone — see [[MovieSideStitch.readVenues]]. */
  private[movies] def readVenues(filmId: FilmId, cinemas: Set[models.Cinema]): Option[VenueSlots] = reads.readVenues(filmId, cinemas)

  def enabled: Boolean = reads.enabled

  /** Test seam: the write concern configured on the `movies` collection. */
  def collectionWriteConcern: Option[WriteConcern] = reads.collectionWriteConcern

  /** Boot-time + periodic full reload of every persisted row. Pages the cursor by
   *  `_id` (keyset, via [[StitchedCorpusScan.scanByKeyset]]) and collects the batches, rather than pulling
   *  the whole corpus through ONE unbounded `find().toFuture()`.
   *
   *  Why paged, not one cursor: a single unbounded find over the whole (~13 MB,
   *  ~1400-row) corpus recursed the async Mongo driver's per-message read-completion
   *  chain (`AsyncSupplier.finish` → `AsyncCompletionHandler` → `SingleResultCallback`)
   *  deep enough to throw `StackOverflowError` on a driver I/O thread once the corpus
   *  grew past a threshold (Sentry KINOWO-19, 2026-07-02). Because the crash lands on
   *  an uncaught I/O thread — NOT on the `Await` here — it isn't caught by any
   *  `Try.recover`; it killed the worker's cold-cache rehydrate and left it in a boot
   *  crash-loop that never warmed the cache. Keyset paging caps how many rows any ONE
   *  cursor delivers synchronously, so the completion chain stays shallow. The result
   *  is still the full corpus on the heap (findAll's contract), just read in
   *  `findAllBatchSize`-row bites.
   *
   *  `StitchedCorpusScan.scanByKeyset` sorts each page by the unique, immutable `_id` index, so — exactly
   *  as the old single sorted cursor did — the scan returns each document once (no
   *  duplicate at a page boundary, no skipped row) even under concurrent writes.
   *
   *  On an INCOMPLETE scan (a batch still failing after its retries) returns
   *  `Seq.empty` — findAll's historical failure contract: `MovieCache.rehydrate` treats
   *  an empty result as "transient Mongo failure, keep the current cache" rather than
   *  acting on a partial corpus. The 60s per-batch timeout (vs the 10s on point writes)
   *  still covers a cold WiredTiger first read after a process boot (10–20 s even when
   *  steady-state finds are <100 ms). */
  def findAll()(using LatestTitleYear): Seq[StoredMovieRecord] = findAllChecked().answered.getOrElse(Seq.empty)

  override def findAllChecked()(using LatestTitleYear): tools.ReadOutcome[Seq[StoredMovieRecord]] = reads.findAllChecked()

  /** The stitched scan's own pages, as each is read — see the trait. */
  override def foreachPage(onPage: Seq[StoredMovieRecord] => Unit)(using LatestTitleYear): tools.ScanOutcome = reads.foreachPage(onPage)

  /** Indexed single-document lookup by `_id` — the `/debug` lazy-details endpoint
   *  fetches one row's per-source breakdown when its table row is expanded.
   *  Mirrors [[findAll]]'s decode; an absent `_id` yields `None`. Best-effort:
   *  failures are logged, not thrown, and reported as `false` so a caller can tell an
   *  absent row from an unreadable one — see the trait doc for what conflating them
   *  costs. A row whose SLOT read failed counts as unreadable too: `MovieSideStitch.decode`
   *  declines to build it, and that `None` means "could not look", not "no such film". */
  override def findByIdChecked(id: FilmId)(using LatestTitleYear): tools.ReadOutcome[StoredMovieRecord] =
    reads.findById(id)

  /** One `_id $in` read for all of `ids` — see the trait. */
  override def findManyChecked(ids: Seq[FilmId])(using LatestTitleYear): Seq[tools.ReadOutcome[StoredMovieRecord]] =
    reads.findMany(ids)

  /** The indexed `_id` lookup without the `screenings` read — see the trait. */
  override def findByIdWithSlotsChecked(id: FilmId)(using LatestTitleYear): tools.ReadOutcome[StoredMovieRecord] =
    reads.findByIdWithSlots(id)

  /** Indexed lookup by the `key` field — see the trait. */
  override def findByKeyChecked(key: CacheKey)(using LatestTitleYear): tools.ReadOutcome[StoredMovieRecord] =
    reads.findByKey(key)

  /** Stream every persisted record through `f`, one keyset page at a time (via
   *  [[StitchedCorpusScan.scanByKeyset]]), so the caller (the read-model reconcile) never holds more than
   *  one batch — `findAllBatchSize` rows — of `movies` at once. The side collections
   *  `StitchedCorpusScan.scanStitched` preloads are NOT bounded that way; see the trait doc. See
   *  [[MoviesKeysetPages]] for the exactly-once + bounded guarantees and the per-batch retry
   *  (the 2026-06-29 served-films flap, where a batch blew its 60s budget under worker
   *  CPU throttle). Returns `true` only when the scan ran to the last page; `false` when
   *  a batch still fails after its retries — so a PRUNING caller
   *  (`ReadModelSweeper.reconcile`) doesn't treat the rows-so-far as the full corpus
   *  and delete the live rows it never reached.
   *
   *  Stitches split-read showtimes back in via the SAME [[StitchedCorpusScan.scanStitched]] path as
   *  [[findAll]] — its callers need them: `ReadModelSweeper.reconcile` PROJECTS
   *  screenings (un-stitched empty showtimes would make it prune every film's
   *  `web_screenings`), and `WorkerShowtimesMetrics` counts them. Prune-safety +
   *  bounded-heap guarantees live in `StitchedCorpusScan.scanStitched`. */
  override def foreachRecord(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome =
    reads.foreachRecord(f)

  /** Count-only scan: pages the movies cursor WITHOUT the `screenings` load [[foreachRecord]]
   *  does, so each row's showtimes are empty. Cheap enough to run on a 5-min metrics timer
   *  without a repeated full-collection screenings read. See the trait doc for the invariant. */
  override def foreachRecordWithoutShowtimes(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome =
    reads.foreachRecordWithoutShowtimes(f)

  override def foreachRecordWithSlots(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome =
    reads.foreachRecordWithSlots(f)

  /** The `updatedAt` range read, through the same stitched scan as [[foreachRecord]] — the
   *  catch-up re-projects what it reads, so a row from here must be as whole as one the
   *  change stream would have delivered. */
  override def foreachRecordUpdatedSince(since: Instant)(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome =
    reads.foreachRecordUpdatedSince(since)(f)

  /** Remove the film `id` with its side-collection rows. */
  def delete(id: FilmId): WriteOutcome = writes.delete(id)

  /** The sweep is [[StrandedSideRows.sweep]]'s; this store only supplies the live `_id`
   *  set, read through the same keyset paging as every other corpus scan but projected
   *  to `_id` alone — a few thousand short strings, not the documents. `None` when a page
   *  still failed after its retries, which the sweep treats as "delete nothing". */
  override def deleteStrandedSideRows(): StrandedSideRows =
    StrandedSideRows.sweep(screenings, slots, liveIds = () => reads.liveIds())

  /** The whole-record write every scrape merge takes — see [[WholeRecordUpsert]]. */
  def upsert(film: FilmId, cacheKey: CacheKey, e: MovieRecord): WriteOutcome =
    writes.upsert(film, cacheKey, e)

  /** The field-level update of a stored row — see [[InPlaceMovieUpdate]]. */
  def updateIfPresent(film: FilmId, cacheKey: CacheKey, before: MovieRecord, after: MovieRecord): Boolean =
    writes.updateIfPresent(film, cacheKey, before, after)

  def close(): Unit = onClose()
}
