package services.movies

import scala.concurrent.Await

import com.mongodb.client.model.UpdateOptions
import models.{CacheKey, FilmId, StoredMovieRecord}
import models.MovieRecord
import org.mongodb.scala.model.Filters
import org.mongodb.scala.SingleObservableFuture

/** THE FIELD-LEVEL UPDATE of a stored film — [[MongoMovieRepository.updateIfPresent]]: the diff from `before` to
 *  `after` split into its three writes (the `movies` patch, the showtime deltas to `screenings`, the slot deltas to
 *  `movie_slots`), each skipped when empty, the side writes applied only once the row is known present, and a patch
 *  naming a dotted cinema written as a guarded whole-document replace.
 *
 *  Built over a [[WholeRecordUpsert]], the stores it writes whole: the `movies` collection, the
 *  side collections, the stamp sequence, the write metrics and the repository's `logger`. `readWhole` is the
 *  repository's read of the stored document the dotted-name fallback patches, decoded under its title rules — its
 *  seam, so a spec can land another write between that read and the replace. */
final class InPlaceMovieUpdate(
  sides:     WholeRecordUpsert,
  readWhole: String => Option[InPlaceMovieUpdate.ReadDocument]
) {
  import sides.{logger, movies, stamps, writeMetrics}

  /** Update the stored row of `film` from `before` to `after` — see [[MovieRepository.updateIfPresent]]. */
  def updateIfPresent(film: FilmId, cacheKey: CacheKey, before: MovieRecord, after: MovieRecord): Boolean = {
    val update = UpdatePlan.between(sides, before, after)
    val at     = sides.clock.instant()
    // `false` for an absent row AND for a failed write — both mean the store does not hold
    // `after`, and `MovieCache.putIfPresent` rolls its copy back on either. A side-collection
    // write that failed counts: its row is what the next identical update retries.
    update.isEmpty || RepositoryWrite.attempt(MovieRepository.Collection, "updateIfPresent",
      s"MovieRepository.updateIfPresent(${cacheKey.cleanTitle}, ${cacheKey.year})", writeMetrics, logger)(
      writeUpdate(film, StoredMovieRecord.keyFor(cacheKey), update, at)) == WriteOutcome.Written
  }

  /** The movies patch, then — once the row is known present — its side-collection deltas. Present when the movies
   *  write matched, OR a side-collection-only change (no movies write, None); false only on Some(0) — the row is
   *  absent, so the side-collection deltas are not applied (no orphan rows) and the row reports not-present. */
  private def writeUpdate(film: FilmId, key: String, update: UpdatePlan, at: java.time.Instant): WriteOutcome =
    if (!patchMovies(film.value, key, update.patch, at).forall(_ > 0)) WriteOutcome.Declined("absent")
    else update.applySideWrites(film, sides, at)

  /** Write the movies half of an update: the documents it matched, or None for a side-collection-only
   *  change, which leaves `movies` alone — `screenings` and `movie_slots` each have a cursor of their
   *  own on the same fan-out (see `MovieChangeStream`). A slots-only change used to TOUCH `movies`
   *  anyway — a one-field `updatedAt` bump standing in for the watcher `movie_slots` did not have —
   *  and once it had one that bump fanned the same change out twice, which is the double projection
   *  the old arrangement existed to avoid.
   *
   *  MongoDB update-operator paths treat '.' as a nesting separator, so a per-source `$set` on
   *  `sourceData.<displayName>` is rejected when a source's displayName has a dot ("Helios Ostrów
   *  Wlkp."); that patch falls back to [[dottedReplace]]. */
  private def patchMovies(id: String, key: String, patch: MovieRecordPatch, at: java.time.Instant): Option[Long] =
    Option.when(!patch.isEmpty) {
      if (patch.data.keysIterator.exists(_.displayName.contains('.'))) dottedReplace(id, key, patch, at)
      else Await.result(movies.updateOne(Filters.eq("_id", id), MovieUpdates.of(patch, stamps.nextAt(at)), new UpdateOptions().upsert(false)).toFuture(), MovieRepository.WriteTimeout)
        .getMatchedCount
    }

  /** The dotted-name fallback: the documents a guarded whole-document replace matched.
   *
   *  It can't drive the field-level diff (the dotted `$set` path is rejected), so it replaces the
   *  whole document. Writing the cache row BLINDLY would NULL any Mongo-owned field the cache lacks
   *  — a rating not yet rehydrated after a restart, or an out-of-band edit (FilmwebUrlAudit). It
   *  reads the current doc and applies the SAME patch to it, so the replace carries exactly the
   *  diff the `$set` path would, every other field preserved. Absent row → nothing to replace →
   *  report not-present.
   *
   *  …and the replace lands only over the document as read, WHOLE: a rating refresh landing between
   *  the read and the replace was wiped by it, the same null this fallback exists to avoid. Not over
   *  its `updatedAt` alone — this process's stamps are strictly increasing, but another process's (a
   *  second worker mid-rollout, a script) can equal the one read, and that write would then be taken
   *  for the row as read. On a mismatch the patch is applied again to the document as it now is. */
  private def dottedReplace(id: String, key: String, patch: MovieRecordPatch, at: java.time.Instant): Long = {
    val ended = tools.GuardedWrite(MovieRepository.DottedReplaceAttempts)(() => readWhole(id)) { asRead =>
      InPlaceMovieUpdate.dottedReplaceRecord(asRead.map(_.record), patch)
    } { (asRead, merged) =>
      // An absent row decided nothing above, so only a row as read reaches here.
      asRead.exists(read => sides.replaceIfUnchanged(id, key, merged, read.whole, at))
    }
    InPlaceMovieUpdate.replaced(id, ended)
  }
}

object InPlaceMovieUpdate {
  /** The rows a dotted replace changed, from how its guarded write ended: one landed, none where the row was absent,
   *  thrown where it changed under every attempt. */
  def replaced(id: String, ended: tools.GuardedWrite[?]): Long = ended match {
    case tools.GuardedWrite.Landed(_)                 => 1L
    case tools.GuardedWrite.Unneeded                  => 0L
    case tools.GuardedWrite.ChangedUnderYou(attempts) =>
      throw new IllegalStateException(s"'$id' changed between its read and its replace $attempts times in a row")
  }

  /** A `movies` document as the dotted-name fallback read it: its `record`, to patch, and `whole`, as
   *  stored, for the replace to be guarded on. */
  final case class ReadDocument(record: MovieRecord, whole: org.bson.BsonDocument)

  /** The full-document replacement to write in the dotted-displayName fallback of
   *  [[updateIfPresent]] (a per-source `$set sourceData.<name>` is rejected when the
   *  name holds a '.'). Apply the SAME field-level patch to the CURRENT persisted
   *  record so the replace carries exactly the diff the `$set` path would — every
   *  Mongo-owned field the in-memory cache row lacks (a rating not yet rehydrated
   *  after a restart, an out-of-band audit edit) is preserved rather than nulled by
   *  blindly writing the cache row. `None` when the row is absent (nothing to
   *  replace → report not-present, don't upsert). Pure — no Mongo I/O. */
  def dottedReplaceRecord(persisted: Option[MovieRecord], patch: MovieRecordPatch): Option[MovieRecord] =
    persisted.map(patch.applyTo)
}
