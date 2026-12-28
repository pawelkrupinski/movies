package services.movies

import scala.concurrent.Await
import scala.concurrent.duration.*

import models.{CacheKey, FilmId, MovieRecord, Source, SourceData}
import org.mongodb.scala.model.Filters
import org.mongodb.scala.{MongoCollection, SingleObservableFuture}

/**
 * The write half of [[MongoMovieRepository]]: the whole-record upsert, the field-level update and the
 * delete with its side-collection rows, over the `movies` collection
 * (`None`: a store that is off, which declines every write).
 *
 * `dottedReplaceRead` is the repository's seam for the stored document the dotted-name fallback of
 * [[InPlaceMovieUpdate]] patches.
 */
final class MongoMovieWrites(
  coll:              => Option[MongoCollection[StoredMovieDto]],
  screenings:        Option[ScreeningsRepository],
  slots:             Option[SlotsRepository],
  slotsForStorage:   Map[Source, SourceData] => Map[Source, SourceData],
  stamps:            tools.MonotonicStampSequence,
  clock:             java.time.Clock,
  writeMetrics:      RepositoryWriteMetrics,
  dottedReplaceRead: (MongoCollection[StoredMovieDto], String) => Option[InPlaceMovieUpdate.ReadDocument],
  logger:            play.api.Logger
) {
  private val WriteTimeout = 10.seconds
  // How a whole record is written over `movies` and its side collections; none without a store.
  private lazy val upserts = coll.map(new WholeRecordUpsert(_, screenings, slots, slotsForStorage, stamps, clock, writeMetrics, logger))
  // How a stored row is updated field by field; none without a store.
  private lazy val updates = upserts.map(u => new InPlaceMovieUpdate(u, dottedReplaceRead(u.movies, _)))

  /** The whole-record write every scrape merge takes — see [[WholeRecordUpsert]]. */
  def upsert(film: FilmId, cacheKey: CacheKey, e: MovieRecord): WriteOutcome =
    upserts.fold[WriteOutcome](WriteOutcome.Declined("no-store"))(_.upsert(film, cacheKey, e))

  /** The field-level update of a stored row — see [[InPlaceMovieUpdate]]. */
  def updateIfPresent(film: FilmId, cacheKey: CacheKey, before: MovieRecord, after: MovieRecord): Boolean =
    updates.exists(_.updateIfPresent(film, cacheKey, before, after))

  /** Remove the film `id` with its side-collection rows. */
  def delete(id: FilmId): WriteOutcome = coll.fold[WriteOutcome](WriteOutcome.Declined("no-store")) { c =>
    RepositoryWrite.attempt(c.namespace.getCollectionName, "delete", s"MovieRepository.delete($id)", writeMetrics, logger) {
      val deleted = Await.result(c.deleteOne(Filters.eq("_id", id.value)).toFuture(), WriteTimeout).getDeletedCount
      if deleted > 0 then RemovalAudit.filmRemoved("movies.delete", id.value, reason = "by-id")
      WriteOutcome.all(screenings.map(_.deleteFilm(id)) ++ slots.map(_.deleteFilm(id)))
    }
  }
}
