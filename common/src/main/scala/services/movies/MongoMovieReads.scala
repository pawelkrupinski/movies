package services.movies

import java.time.Instant

import scala.concurrent.duration.*

import models.{CacheKey, FilmId, StoredMovieRecord}
import org.bson.conversions.Bson
import org.mongodb.scala.bson.BsonDateTime
import org.mongodb.scala.MongoCollection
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
  logger:     play.api.Logger,
  // What each read caps a title's year by: read ONCE at the read's start (CLAUDE.md, "Read once"), a whole-corpus
  // scan included, so its rows are titled under one year.
  clock:      java.time.Clock
) {
  private def yearNow(): LatestTitleYear = LatestTitleYear.of(clock)

  /** The film's slots at `cinemas`, read from those venues alone — see [[MovieSideStitch.readVenues]]. */
  def readVenues(filmId: String, cinemas: Set[models.Cinema]): Option[VenueSlots] = stitch.readVenues(filmId, cinemas)

  /** Whether the store is on (a database is configured). */
  def enabled: Boolean = coll.isDefined

  /** Test seam: the write concern configured on the `movies` collection. */
  def collectionWriteConcern: Option[com.mongodb.WriteConcern] = coll.map(_.writeConcern)

  /** The live `_id` set, projected to `_id` alone; `None` when a page still failed after its retries. */
  def liveIds(): Option[Set[String]] = coll.flatMap(pages.ids)

  def findAllChecked(): tools.ReadOutcome[Seq[StoredMovieRecord]] = coll match {
    case Some(_) =>
      val buf = Vector.newBuilder[StoredMovieRecord]
      scan.scanStitched(batch => buf ++= batch)(using yearNow()).collected(buf.result())
    case None => tools.ReadOutcome.Answered(Seq.empty)
  }

  def foreachPage(onPage: Seq[StoredMovieRecord] => Unit): tools.ScanOutcome = coll match {
    case Some(_) => scan.scanStitched(onPage)(using yearNow())
    case None    => onPage(Seq.empty); tools.ScanOutcome.complete
  }

  def foreachRecord(f: StoredMovieRecord => Unit): tools.ScanOutcome =
    scan.scanStitched(_.foreach(f))(using yearNow())

  def foreachRecordWithoutShowtimes(f: StoredMovieRecord => Unit): tools.ScanOutcome =
  {
    given LatestTitleYear = yearNow()
    scan.scanByKeyset(Filters.empty())(_.foreach(dto => f(StoredMovieDto.toDomain(dto, normalizer))))
  }

  def foreachRecordWithSlots(f: StoredMovieRecord => Unit): tools.ScanOutcome =
    scan.scanStitched(_.foreach(f), withShowtimes = false)(using yearNow())

  def foreachRecordUpdatedSince(since: Instant)(f: StoredMovieRecord => Unit): tools.ScanOutcome =
    scan.scanStitched(_.foreach(f), filter = Filters.gt("updatedAt", BsonDateTime(since.toEpochMilli)))(using yearNow())

  def findById(id: FilmId): tools.ReadOutcome[StoredMovieRecord] =
    findOneChecked(Filters.eq("_id", id.value), s"findById($id)")

  def findByIdWithSlots(id: FilmId): tools.ReadOutcome[StoredMovieRecord] =
    findOneChecked(Filters.eq("_id", id.value), s"findByIdWithSlots($id)", withShowtimes = false)

  def findByKey(key: CacheKey): tools.ReadOutcome[StoredMovieRecord] =
    findOneChecked(Filters.eq("key", StoredMovieRecord.keyFor(key)), s"findByKey(${StoredMovieRecord.keyFor(key)})")

  private def findOneChecked(filter: Bson, what: String, withShowtimes: Boolean = true): tools.ReadOutcome[StoredMovieRecord] = coll match {
    case Some(c) =>
      tools.MongoRead.one(what, 10.seconds)(c.find(filter).headOption()) match {
        case tools.ReadOutcome.Answered(dto) =>
          // A row whose slots or screenings could not be read is not readable either.
          stitch.decode(dto, withShowtimes)(using yearNow()).fold[tools.ReadOutcome[StoredMovieRecord]](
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
