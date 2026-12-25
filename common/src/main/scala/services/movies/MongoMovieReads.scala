package services.movies

import java.time.Instant

import scala.concurrent.duration.*

import models.{CacheKey, FilmId, StoredMovieRecord}
import org.bson.conversions.Bson
import org.mongodb.scala.bson.BsonDateTime
import org.mongodb.scala.{MongoCollection, ObservableFuture}
import org.mongodb.scala.model.Filters
import services.evidence.LatestTitleYear
import services.titles.TitleNormalizer

/**
 * The read half of [[MongoMovieRepository]]: the keyset-paged, stitched corpus scans and the indexed
 * single-row lookups over the `movies` collection (`None`: a store that is off, which reads nothing).
 *
 * Built from its parts by [[MongoMovies]]. Every read goes through [[MoviesKeysetPages]] (exactly-once paging by `_id`, the per-batch retry),
 * [[StitchedCorpusScan]] (each page made whole from `screenings` and `movie_slots`) and
 * [[MovieSideStitch]] (one row made whole) — the repository's own docs carry the contracts.
 */
final class MongoMovieReads(
  coll:       => Option[MongoCollection[StoredMovieDto]],
  stitch:     MovieSideStitch,
  pages:      MoviesKeysetPages,
  scan:       StitchedCorpusScan,
  normalizer: TitleNormalizer,
  logger:     play.api.Logger
) {
  private val ReadTimeout = 10.seconds
  /** The film's slots at `cinemas`, read from those venues alone — see [[MovieSideStitch.readVenues]]. */
  def readVenues(filmId: FilmId, cinemas: Set[models.Cinema]): Option[VenueSlots] = stitch.readVenues(filmId, cinemas)

  /** Whether the store is on (a database is configured). */
  def enabled: Boolean = coll.isDefined

  /** Test seam: the write concern configured on the `movies` collection. */
  def collectionWriteConcern: Option[com.mongodb.WriteConcern] = coll.map(_.writeConcern)

  /** The live `_id` set, projected to `_id` alone; `None` when a page still failed after its retries. */
  def liveIds(): Option[Set[FilmId]] = coll.flatMap(pages.ids).map(_.map(FilmId(_)))

  def findAllChecked()(using LatestTitleYear): tools.ReadOutcome[Seq[StoredMovieRecord]] = coll match {
    case Some(_) =>
      val buf = Vector.newBuilder[StoredMovieRecord]
      scan.scanStitched(batch => buf ++= batch).collected(buf.result())
    case None => tools.ReadOutcome.Answered(Seq.empty)
  }

  def foreachPage(onPage: Seq[StoredMovieRecord] => Unit)(using LatestTitleYear): tools.ScanOutcome = coll match {
    case Some(_) => scan.scanStitched(onPage)
    case None    => onPage(Seq.empty); tools.ScanOutcome.complete
  }

  def foreachRecord(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome =
    scan.scanStitched(_.foreach(f))

  def foreachRecordWithoutShowtimes(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome =
    scan.scanByKeyset(Filters.empty())(_.foreach(dto => f(StoredMovieDto.toDomain(dto, normalizer))))

  def foreachRecordWithSlots(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome =
    scan.scanStitched(_.foreach(f), models.ShowtimeReading.Skipped)

  def foreachRecordUpdatedSince(since: Instant)(f: StoredMovieRecord => Unit)(using LatestTitleYear): tools.ScanOutcome =
    scan.scanStitched(_.foreach(f), filter = Filters.gt("updatedAt", BsonDateTime(since.toEpochMilli)))

  def findById(id: FilmId)(using LatestTitleYear): tools.ReadOutcome[StoredMovieRecord] =
    findOneChecked(Filters.eq("_id", id.value), s"findById($id)")

  /** One `_id $in` read per [[MoviesKeysetPages.batchSize]] ids (the cap the corpus scan's pages hold too, so no read names more),
   *  each stitched in one pair of side reads — each id's outcome as [[findById]]'s: the row, absent when no document holds
   *  it, failed when the read or its side reads failed (a failed chunk fails every id of it, no other). */
  def findMany(ids: Seq[FilmId])(using LatestTitleYear): Seq[tools.ReadOutcome[StoredMovieRecord]] =
    ids.grouped(pages.batchSize).toSeq.flatMap(findChunk)

  private def findChunk(ids: Seq[FilmId])(using LatestTitleYear): Seq[tools.ReadOutcome[StoredMovieRecord]] = {
    val what = s"findMany(${ids.size} ids)"
    (coll, ids) match {
      case (None, _)  => ids.map(id => tools.ReadOutcome.none(s"film $id"))
      case (Some(c), _) =>
        tools.MongoRead(ReadTimeout)(c.find(Filters.in("_id", ids.map(_.value)*)).batchSize(tools.MongoReplies.Films).toFuture()) match {
          case tools.ReadOutcome.Answered(dtos) =>
            val decoded = stitch.decodeMany(dtos)
            ids.map(id => decoded.get(id.value).fold[tools.ReadOutcome[StoredMovieRecord]](tools.ReadOutcome.none(s"film $id")) {
              _.fold[tools.ReadOutcome[StoredMovieRecord]](
                tools.ReadOutcome.Failed(tools.ReadFailure.Thrown(new IllegalStateException(s"$what: a side-collection read failed for $id"))))(tools.ReadOutcome.Answered(_))
            })
          case absent: tools.ReadOutcome.Absent => ids.map(_ => absent)
          case failed @ tools.ReadOutcome.Failed(cause) =>
            logger.warn(s"MovieRepository.$what failed: ${cause.explain}")
            pages.countIfUndecodable(cause.exception)
            ids.map(_ => failed)
        }
    }
  }

  def findByIdWithSlots(id: FilmId)(using LatestTitleYear): tools.ReadOutcome[StoredMovieRecord] =
    findOneChecked(Filters.eq("_id", id.value), s"findByIdWithSlots($id)", models.ShowtimeReading.Skipped)

  def findByKey(key: CacheKey)(using LatestTitleYear): tools.ReadOutcome[StoredMovieRecord] =
    findOneChecked(Filters.eq("key", StoredMovieRecord.keyFor(key)), s"findByKey(${StoredMovieRecord.keyFor(key)})")

  private def findOneChecked(filter: Bson, what: String, showtimes: models.ShowtimeReading = models.ShowtimeReading.Included)(using LatestTitleYear): tools.ReadOutcome[StoredMovieRecord] = coll match {
    case Some(c) =>
      tools.MongoRead.one(what, ReadTimeout)(c.find(filter).headOption()) match {
        case tools.ReadOutcome.Answered(dto) =>
          // A row whose slots or screenings could not be read is not readable either.
          stitch.decode(dto, showtimes).fold[tools.ReadOutcome[StoredMovieRecord]](
            tools.ReadOutcome.Failed(tools.ReadFailure.Thrown(new IllegalStateException(s"$what: a side-collection read failed"))))(tools.ReadOutcome.Answered(_))
        case absent: tools.ReadOutcome.Absent => absent
        case failed @ tools.ReadOutcome.Failed(cause) =>
          logger.warn(s"MovieRepository.$what failed: ${cause.explain}")
          pages.countIfUndecodable(cause.exception)
          failed
      }
    case None => tools.ReadOutcome.none(what)
  }
}
