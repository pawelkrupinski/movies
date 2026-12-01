package services.movies

import models.{CacheKey, FilmId, MovieRecord}
import play.api.Logging

/** The writes [[CaffeineMovieCache]] makes through to its [[MovieRepository]] and into its [[ResidentCorpus]], each carried out
 *  as [[CacheWrites]] decided it: the repository call, then the cache put back or the film announced. The leaf of the cache's
 *  writes (an `adapter` row of the design rules): the locks and Caffeine's compute that serialise them stay the cache's. */
private[movies] final class ResidentWrites(repository: MovieRepository & MovieChangeFeed, resident: ResidentCorpus,
                                           listingIntakeMetrics: ListingIntakeMetrics) extends Logging {
  import resident.{announce, changed, evict, store, touch}

  /** Persist a row at `key` under `id`: refused when another film holds the key, rolled back when the write failed or was held. */
  def persist(key: CacheKey, e: MovieRecord, id: FilmId): WriteOutcome = CacheWrites.heldByAnother(resident.index.idOf(key), id) match {
    case Some(holder) =>
      // A DIFFERENT film already answers to this key: two films sharing a title and a
      // year. Writing would put a second document under one key and drop the holder out
      // of the cache — the property spec's first find. The row stays where it is instead.
      logger.warn(s"Refusing to write '${key.cleanTitle}' (${key.year.getOrElse("—")}) as $id: another film " +
        s"($holder) holds that key. The row keeps its current key.")
      WriteOutcome.Declined("key-held-by-another-film")
    case None => repository.writeFence.writing(id) {
      val clean  = ResidentRecords.withoutZeroRatings(e)
      val prior  = resident.held(key)
      val cached = resident.shape.replacing(prior, clean)
      store(key, cached, id)
      // `clean` may carry stripped slots (folds/canonicalize read from the stripped cache);
      // `upsert` re-stitches those from the film's screenings so a full write never deletes them.
      val outcome = repository.upsert(id, key, clean)
      // A write that FAILED -- or that `movies` DECLINED because another document holds the key or tmdbId, which writes nothing
      // just the same -- leaves the cache as it was before it. Kept, the unwritten row made every later identical scrape diff
      // as a no-op (`putIfPresent`'s write guard compares against it), so the write was never retried: on 2026-09-24 a codec bug
      // failed 34 upserts over ~6h and two new films never reached the site until a restart. Rolled back, the next scrape finds
      // the row as Mongo has it -- absent for a new film, so it `put`s again -- and retries (a held identity is usually a merge's
      // losers, gone by then). Only if the entry is still the one written here: a concurrent writer or an eviction may have
      // replaced it since. A failure itself is logged and counted by the repository.
      if (CacheWrites.restoresCache(outcome)) {
        prior.fold(resident.unstore(key, cached))(resident.restore(key, cached, _, id))
        announce(key)
      }
      touch()
      outcome
    }
  }

  /** Write the identity projection's row at `key` under `id`, the film's earlier key evicted when it moved. */
  def writeProjected(id: FilmId, key: CacheKey, e: MovieRecord): WriteOutcome =
    CacheWrites.heldByAnother(resident.index.idOf(key), id).fold(
      repository.writeFence.writing(id) {
        val clean   = ResidentRecords.withoutZeroRatings(e)
        val outcome = repository.upsert(id, key, clean)
        if (outcome == WriteOutcome.Written) {
          resident.index.keyOf(id).filter(_ != key).foreach(evict)
          store(key, resident.shape.replacing(resident.held(key), clean), id)
          touch()
        }
        outcome
      })(_ => WriteOutcome.IdentityHeld)

  /** The patch of a projected row resident as `before`, written when it still is `before` at `key` under `id`; whether it landed. */
  def patch(id: FilmId, key: CacheKey, before: MovieRecord, after: MovieRecord, only: Option[Set[models.Source]]): Boolean =
    resident.index.idOf(key).contains(id) && repository.writeFence.writing(id) {
      // Resident as the projection read it: what the store holds, so the patch from it is the whole change.
      resident.held(key).exists(_ eq before) && {
        val clean = ResidentRecords.withoutZeroRatings(after)
        // Diffed only `only` when given: the sources that may differ, every other the same slot on both sides.
        val diff = CacheWrites.diffOf(before, clean, only)
        repository.updateIfPresent(id, key, diff.before, diff.after) &&
          { store(key, resident.shape.over(before, clean), id); touch(); true }
      }
    }

  /** Delete the film `id` the projection retired, its row evicted and the removal audited. */
  def retire(id: FilmId): WriteOutcome = {
    val outcome = repository.delete(id)
    if (outcome == WriteOutcome.Written) {
      resident.index.keyOf(id).foreach(evict)
      RemovalAudit.filmRemoved("identity.projection", id.value, reason = "retired-by-overlap")
      touch()
    }
    outcome
  }

  /** The repository half of a conditional write: write the `diff` and announce the film changed, or on failure put the
   *  resident `prior` back in place of `updated`. */
  def writeThrough(key: CacheKey, id: FilmId, prior: MovieRecord, updated: MovieRecord, diff: CacheWrites.Diff): Boolean = {
    // ITS RESULT, not `true` -- fixed 2026-09-13: a genuine persistence failure (the Mongo document didn't match, or the write
    // threw and was caught into `false`) was invisible at every caller, the cache looking correct while Mongo silently never
    // caught up.
    val wrote = repository.updateIfPresent(id, key, diff.before, diff.after)
    if (!wrote) {
      logger.warn(s"MovieCache.putIfPresent(${key.cleanTitle}, ${key.year.getOrElse("—")}): " +
        "the repository write reported failure for a row the cache still holds resident " +
        "— the Mongo document didn't match, or the write itself failed.")
      listingIntakeMetrics.recordWriteSkipped(ListingIntakeMetrics.SkipReason.RepositoryWriteFailed)
      // ...and put the resident row BACK. The write guard diffs against it, so a cache left holding the state Mongo never took
      // would make the next identical update look like a no-op: skipped, reported as success, the failure healed in memory and
      // never in Mongo. `replace` only if it is still ours: an eviction may have replaced it.
      if (resident.restore(key, updated, prior, id)) announce(key)
    }
    touch()
    if (wrote) changed(id)
    wrote
  }

  /** Delete the film at `key` from the store, and from the resident corpus once it is gone: the id the index holds, else the
   *  stored row's. Whether it is deleted. */
  def deleteAt(key: CacheKey, stored: => Option[FilmId]): Boolean = {
    val deleted = resident.index.idOf(key).orElse(stored).forall(repository.delete(_) == WriteOutcome.Written)
    if (deleted) { evict(key); touch() }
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
