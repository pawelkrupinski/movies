package services.movies

import models.FilmId

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.reflect.ClassTag

import com.mongodb.WriteConcern
import com.mongodb.client.model.ReplaceOptions
import org.mongodb.scala.model.{BulkWriteOptions, DeleteManyModel, Filters, ReplaceOneModel, Sorts}
import org.mongodb.scala.{MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}

/**
 * A Mongo side collection keyed by [[SlotKeyed]] — `screenings` and `movie_slots` share the addressing, so what follows
 * was written twice, once per store, alike but for the store's name: opening the collection, every write's exception
 * handling ([[RepositoryWrite]]), the slot and film deletes and what they tell the [[RemovalAudit]], the
 * whole-collection reads and bulk deletes [[StrandedSideRows]] sweeps through, the two row reads both stores make
 * (the keyset scan of every row and one row by its composite `_id`) and the two row writes (a film's rows replaced
 * in one bulk round-trip with its stale rows pruned, and one row replaced by its `_id`).
 *
 * @param sharedDb       the database; `None` holds no rows, and every write is declined.
 * @param storeName      the store as its log lines name it (`ScreeningsRepository`).
 * @param collectionName the collection, as its write failures are counted and its removals audited.
 * @param auditedRows    what the removal audit calls a film's rows here (`screenings`, `slots`).
 * @param rowId          a row's composite `_id` ([[SlotKeyed.idOf]]), as its DTO holds it.
 */
trait MongoSlotKeyedRows[Dto: ClassTag](
  sharedDb:       Option[MongoDatabase],
  storeName:      String,
  collectionName: String,
  auditedRows:    String,
  paging:         tools.MongoReplies.Paging,
  writeMetrics:   RepositoryWriteMetrics,
  rowId:          Dto => SideRowId
) extends SlotKeyedRows with play.api.Logging {
  private val ReadTimeout30s = 30.seconds
  private val WriteTimeout = 10.seconds
  private val BulkWriteTimeout = 30.seconds
  private val PageReadTimeout = 60.seconds
  private val ReadTimeout10s = 10.seconds
  /** The collection, with the movie codecs, unjournaled W1 writes and the slot-keyed indexes; `None` (no database)
   *  holds no rows. */
  protected final lazy val rowsCollection: Option[MongoCollection[Dto]] = sharedDb.map { db =>
    val c = db.withCodecRegistry(MovieCodecs.registry).getCollection[Dto](collectionName)
      .withWriteConcern(WriteConcern.W1.withJournal(false))
    SlotKeyed.ensureIndexes(db, collectionName, storeName)
    c
  }

  /** Every write's exception handling — see [[RepositoryWrite]]. */
  protected def write(op: String, what: => String)(body: => WriteOutcome): WriteOutcome =
    RepositoryWrite.attempt(collectionName, op, what, writeMetrics, logger)(body)

  /** The rows matching `filter`, `replies` a reply, as `keyed` makes them a map; a failed read logged as `what`. No
   *  collection wired at all answers empty, not failed: there is simply nothing to read. */
  protected def rowsMatching[K, V](filter: org.bson.conversions.Bson, replies: Int, what: String)(
      keyed: Seq[Dto] => Map[K, V]): tools.ReadOutcome[Map[K, V]] =
    rowsCollection.fold[tools.ReadOutcome[Map[K, V]]](tools.ReadOutcome.Answered(Map.empty)) { c =>
      SlotKeyed.logged(tools.MongoRead(ReadTimeout30s)(c.find(filter).batchSize(replies).toFuture()).map(keyed), s"$storeName.$what", logger.warn(_))
    }

  def deleteSlot(filmId: FilmId, slotKey: String): WriteOutcome = onRows[WriteOutcome](WriteOutcome.Declined("no-store")) { c =>
    write("deleteSlot", s"$storeName.deleteSlot($filmId,$slotKey)") {
      val _ = Await.result(c.deleteOne(Filters.eq("_id", SlotKeyed.idOf(filmId, slotKey).value)).toFuture(), WriteTimeout)
      RemovalAudit.slotRemoved(s"$collectionName.deleteSlot", filmId, slotKey, "slot-deleted")
      WriteOutcome.Written
    }
  }

  def deleteFilm(filmId: FilmId): WriteOutcome = onRows[WriteOutcome](WriteOutcome.Declined("no-store")) { c =>
    write("deleteFilm", s"$storeName.deleteFilm($filmId)") {
      val deleted = Await.result(c.deleteMany(SlotKeyed.filmFilter(filmId)).toFuture(), WriteTimeout).getDeletedCount
      if deleted > 0 then
        RemovalAudit.screeningsCleared(s"$collectionName.deleteFilm", filmId, deleted.toInt, remaining = 0,
          reason = "film-deleted", what = auditedRows)
      WriteOutcome.Written
    }
  }

  /** `dto` written whole over its row, which is created when absent. */
  protected def replacement(dto: Dto): ReplaceOneModel[Dto] =
    ReplaceOneModel(Filters.eq("_id", rowId(dto).value), dto, new ReplaceOptions().upsert(true))

  /** [[replacement]] of one row, in a round-trip of its own. */
  protected def replaceRow(c: MongoCollection[Dto], dto: Dto): Unit = {
    val _ = Await.result(c.replaceOne(Filters.eq("_id", rowId(dto).value), dto, new ReplaceOptions().upsert(true)).toFuture(), WriteTimeout)
  }

  /** A `replaceFilm`'s write: ONE ordered bulk round-trip of every row of `rows` replaced, then a single `deleteMany` of
   *  the film's rows `keep` does not name ([[SlotKeyed.staleSlotsFilter]]: `keep` empty clears the film), the stale rows
   *  it pruned told to the removal audit. Ordered, so the delete never races ahead of a row this same call re-writes;
   *  never an empty request list (the delete is always there), so the driver's empty-`bulkWrite` rejection is unreachable. */
  protected def replaceFilmRows(c: MongoCollection[Dto], filmId: FilmId, rows: Seq[Dto], keep: Set[String]): Unit = {
    val dropStale = DeleteManyModel[Dto](SlotKeyed.staleSlotsFilter(filmId, keep))
    val pruned    = Await.result(c.bulkWrite(rows.map(replacement) :+ dropStale, new BulkWriteOptions().ordered(true)).toFuture(), BulkWriteTimeout).getDeletedCount
    if pruned > 0 then
      RemovalAudit.screeningsCleared(s"$collectionName.replaceFilm", filmId, pruned.toInt, remaining = keep.size,
        reason = "stale-slot-prune", what = auditedRows)
  }

  private def onRows[A](none: => A)(read: MongoCollection[Dto] => A): A = rowsCollection.fold(none)(read)

  def filmIdsChecked(): tools.ReadOutcome[Set[FilmId]] =
    onRows(tools.ReadOutcome.Answered(Set.empty[FilmId]))(SlotKeyed.distinctFilmIdsChecked(_, storeName, logger.warn(_)))

  def rowIdsChecked(): tools.ReadOutcome[Set[SideRowId]] =
    onRows(tools.ReadOutcome.Answered(Set.empty[SideRowId]))(SlotKeyed.rowIdsChecked(_, storeName, logger.warn(_), paging))

  def rowWrittenAtChecked(): tools.ReadOutcome[Map[SideRowId, java.time.Instant]] =
    onRows(tools.ReadOutcome.Answered(Map.empty[SideRowId, java.time.Instant]))(SlotKeyed.rowWrittenAtChecked(_, storeName, logger.warn(_), paging))

  def deleteRows(ids: Set[SideRowId]): Long = onRows(0L)(SlotKeyed.deleteRows(_, ids, collectionName, writeMetrics, logger))

  def deleteFilms(filmIds: Set[FilmId]): Long = onRows(0L)(SlotKeyed.deleteFilms(_, filmIds, collectionName, writeMetrics, logger))

  /** Every row of `c`, keyset-paged by `_id` ([[tools.KeysetScan]]) rather than pulled through ONE unbounded
   *  `find().toFuture()`, which recursed the async Mongo driver into a `StackOverflowError` on a driver I/O thread
   *  once the collection grew (Sentry KINOWO-19). `replies` rows a reply. An INCOMPLETE scan (a page still failing
   *  after retries) is a failed read, never "no film has a row". */
  protected def allRowsChecked(c: MongoCollection[Dto], replies: Int): tools.ReadOutcome[Vector[Dto]] =
    tools.KeysetScan.collect[Dto, Dto](tools.KeysetScan.scan[Dto](
      label          = s"$storeName keyset batch",
      paging         = paging,
      keyOf          = rowId(_).value,
      fetchPage      = (afterId, limit) => Await.result(
        c.find(afterId.fold(Filters.empty())(Filters.gt("_id", _))).sort(Sorts.ascending("_id")).limit(limit).batchSize(replies).toFuture(), PageReadTimeout),
      onIncomplete   = exception =>
        logger.error(s"$storeName.findAll keyset scan failed after retries: ${exception.getClass.getSimpleName}: ${exception.getMessage}")
    ))(Seq(_))

  /** One stored row, or None when it is absent OR unreadable (logged at WARN) — the two cases a point write treats alike,
   *  because both mean "we cannot say this write is redundant". */
  protected def storedRow(c: MongoCollection[Dto], filmId: FilmId, slotKey: String): Option[Dto] =
    tools.WarnedRead.option(logger, s"$storeName read of $filmId/$slotKey")(
      Await.result(c.find(Filters.eq("_id", SlotKeyed.idOf(filmId, slotKey).value)).first().toFuture(), ReadTimeout10s)).flatMap(Option(_))
}
