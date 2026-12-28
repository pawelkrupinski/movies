package services.movies

import models.{CacheKey, FilmId, MovieRecord}
import play.api.Logging

/** The writes [[CaffeineMovieCache]] makes through to its [[MovieRepository]] and into its [[ResidentCorpus]], each carried out
 *  as [[CacheWrites]] decided it: the repository call, then the cache put back or the film announced. The leaf of the cache's
 *  writes (an `adapter` row of the design rules): the locks and Caffeine's compute that serialise them stay the cache's. */
private[movies] final class ResidentWrites(repository: MovieRepository & MovieChangeFeed, resident: ResidentCorpus,
                                           listingIntakeMetrics: ListingIntakeMetrics) extends Logging {
  import resident.{announce, changed, evict, store, touch}

  /** Run a local write of the row RESIDENT at `key` inside the repository's write fence, so a
   *  change-stream read taken before it cannot roll it back (see [[FilmWriteFence]]). A key
   *  with no resident row has nothing a read could roll back — and nothing to write. */
  def fencingResident[A](key: CacheKey)(write: => A): A =
    resident.index.idOf(key).fold(write)(repository.writeFence.writing(_)(write))

  /** Write the identity projection's row at `key` under `id`, the film's earlier key evicted when it moved. */
  def writeProjected(id: FilmId, key: CacheKey, e: MovieRecord, at: java.time.Instant): WriteOutcome =
    CacheWrites.heldByAnother(resident.index.idOf(key), id).fold(
      repository.writeFence.writing(id) {
        val clean   = ResidentRecords.withoutZeroRatings(e)
        val outcome = repository.upsert(id, key, clean)
        if outcome == WriteOutcome.Written then {
          resident.index.keyOf(id).filter(_ != key).foreach(evict)
          store(key, resident.shape.replacing(resident.held(key), clean), id)
          resident.touchAt(at)
        }
        outcome
      })(_ => WriteOutcome.IdentityHeld)

  /** The patch of a projected row resident as `before`, written when it still is `before` at `key` under `id`; whether it landed. */
  def patch(id: FilmId, key: CacheKey, before: MovieRecord, after: MovieRecord, only: Option[Set[models.Source]], at: java.time.Instant): Boolean =
    resident.index.idOf(key).contains(id) && repository.writeFence.writing(id) {
      // Resident as the projection read it: what the store holds, so the patch from it is the whole change.
      resident.held(key).exists(_ eq before) && {
        val clean = ResidentRecords.withoutZeroRatings(after)
        // Diffed only `only` when given: the sources that may differ, every other the same slot on both sides.
        val diff = CacheWrites.diffOf(before, clean, only)
        repository.updateIfPresent(id, key, diff.before, diff.after) &&
          { store(key, resident.shape.over(before, clean), id); resident.touchAt(at); true }
      }
    }

  /** The repository half of a conditional write: write the `diff` and announce the film changed, or on failure put the
   *  resident `prior` back in place of `updated`. */
  def writeThrough(key: CacheKey, id: FilmId, prior: MovieRecord, updated: MovieRecord, diff: CacheWrites.Diff): Boolean = {
    // ITS RESULT, not `true` -- fixed 2026-09-13: a genuine persistence failure (the Mongo document didn't match, or the write
    // threw and was caught into `false`) was invisible at every caller, the cache looking correct while Mongo silently never
    // caught up.
    val wrote = repository.updateIfPresent(id, key, diff.before, diff.after)
    if !wrote then {
      logger.error(s"MovieCache.putIfPresent(${key.cleanTitle}, ${key.year.fold("—")(_.toString)}): " +
        "the repository write reported failure for a row the cache still holds resident " +
        "— the Mongo document didn't match, or the write itself failed.")
      listingIntakeMetrics.recordWriteSkipped(ListingIntakeMetrics.SkipReason.RepositoryWriteFailed)
      // ...and put the resident row BACK. The write guard diffs against it, so a cache left holding the state Mongo never took
      // would make the next identical update look like a no-op: skipped, reported as success, the failure healed in memory and
      // never in Mongo. `replace` only if it is still ours: an eviction may have replaced it.
      if resident.restore(key, updated, prior, id) then announce(key)
    }
    touch()
    if wrote then changed(id)
    wrote
  }

  /** Delete the film at `key` from the store, and from the resident corpus once it is gone: the id the index holds, else the
   *  stored row's. Whether it is deleted. */
  def deleteAt(key: CacheKey, stored: => Option[FilmId]): Boolean = {
    val deleted = resident.index.idOf(key).orElse(stored).forall(repository.delete(_) == WriteOutcome.Written)
    if deleted then { evict(key); touch() }
    deleted
  }

  /** Drop the row at `key` from the resident corpus and the store: the id the index holds, else the stored row's. */
  def invalidate(key: CacheKey, stored: => Option[FilmId]): Unit = {
    val id = resident.index.idOf(key)
    evict(key)
    id.orElse(stored).foreach(repository.delete)
    touch()
  }
}
