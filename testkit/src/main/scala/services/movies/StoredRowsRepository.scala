package services.movies

import scala.collection.mutable

import models.MovieRecord
import models.{CacheKey, FilmId, StoredMovieRecord}
import services.titles.TitleNormalizer
import tools.ChangeStreamLiveness

/** A [[MovieRepository]] that answers `findAll` with the rows it was given and RECORDS
 *  writes without applying them — for specs about what a cache or a fold does with a
 *  corpus it has been handed (a hydrate over colliding documents, a fold plan), where the
 *  write-through of [[InMemoryMovieRepository]] would fold the seed into one row per key
 *  and hide the very shape under test. `rows` is by-name so a spec can hand over a
 *  sequence that changes between calls (a boot hydrate that finds Mongo empty once). */
open class StoredRowsRepository(rows: => Seq[StoredMovieRecord],
                           override val normalizer: TitleNormalizer) extends MovieRepository with MovieChangeFeed with KeyAddressedMovieWrites {
  override val changeStreamLiveness: ChangeStreamLiveness = ChangeStreamLiveness.unwatched(tools.SpecClock.Pinned)
  val upserts = mutable.ListBuffer.empty[(FilmId, String, MovieRecord)]
  def enabled: Boolean = true
  def findAll()(using services.evidence.LatestTitleYear): Seq[StoredMovieRecord] = rows
  def delete(id: FilmId): WriteOutcome = WriteOutcome.Written
  def upsert(id: FilmId, key: CacheKey, e: MovieRecord): WriteOutcome = { upserts += ((id, key.cleanTitle, e)); WriteOutcome.Written }
  def updateIfPresent(id: FilmId, key: CacheKey, before: MovieRecord, after: MovieRecord): Boolean = false
  override def close(): Unit = ()
}
