package services.movies

import models.FilmId

import java.time.Instant

import scala.concurrent.duration.*
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.reflect.ClassTag

import org.mongodb.scala.bson.conversions.Bson
import org.mongodb.scala.model.{Aggregates, Filters, Projections}
import org.mongodb.scala.{Document, MongoCollection, ObservableFuture, SingleObservableFuture}
import tools.KeysetScan

/**
 * What every slot-keyed side collection answers and does whatever its row type — the seam
 * [[StrandedSideRows]] sweeps through, the deletes, the change ring. Both
 * [[ScreeningsRepository]] and [[SlotsRepository]] extend it, so a sweep asks the same
 * questions of each store and the rule deciding what is stranded lives once, above both.
 */
trait SlotKeyedRows {
  /** The DISTINCT `filmId`s with at least one row here — failed when the read did not succeed,
   *  which a caller deleting on this store's behalf must skip, not treat as empty. Never a full document read: `screenings` is
   *  129 MB fleet-wide, and the answer is a few thousand short strings. */
  def filmIdsChecked(): tools.ReadOutcome[Set[FilmId]]

  /** Drop every row of every film in `filmIds` in one write; returns the rows removed.
   *  The batch counterpart of `deleteFilm`, for a caller holding a SET of films to clear
   *  that wants one round-trip rather than one per film. */
  def deleteFilms(filmIds: Set[FilmId]): Long

  /** Every row `_id` here (`filmId + IdSep + slotKey`), failed when the read did not succeed —
   *  the id strings only, never the rows. The stranded sweep compares the two side
   *  collections' id sets: a `screenings` row with no `movie_slots` twin projects nothing. */
  def rowIdsChecked(): tools.ReadOutcome[Set[String]]

  /** Which of `ids` are rows here, failed when the read did not succeed — an existence check that
   *  never reads the rows. A store that can look the ids up directly overrides it. */
  def existingRowIdsChecked(ids: Set[String]): tools.ReadOutcome[Set[String]] = rowIdsChecked().map(_.intersect(ids))

  /** Every row `_id` with the instant it was last WRITTEN (`updatedAt`, which the no-op write
   *  guards leave alone), failed when the read did not succeed. A sweep that must not touch rows
   *  a newer deploy may have just written — [[RetiredVenueRows]] — ages them by this. */
  def rowWrittenAtChecked(): tools.ReadOutcome[Map[String, Instant]]

  /** Drop the rows with exactly these `_id`s in one write; returns the rows removed. */
  def deleteRows(ids: Set[String]): Long

  /** Drop one slot's row (the slot left the film's listings). */
  def deleteSlot(filmId: FilmId, slotKey: String): WriteOutcome

  /** Drop all of a film's rows (the film was deleted, or merged away). */
  def deleteFilm(filmId: FilmId): WriteOutcome

  /** Push: ring `onChange(filmId)` whenever a film's rows actually change, so the
   *  change-stream fanout can re-read (re-stitch) and re-dispatch that film. A no-op write
   *  (an identical slot, unchanged showtimes) does NOT ring — mirroring the `movies` no-op
   *  guard. Returns a handle to stop watching, or None when this impl can't push.
   *
   *  `movie_slots` deliberately had no cursor once, on the reasoning that every slot write
   *  rides a `movies` write and a second stream would fan one logical change out twice.
   *  Prod disproved the premise (2026-09-07): `MovieRepository.upsert` skips the `movies`
   *  write when the document is unchanged — and under the split the document carries
   *  neither slots nor showtimes, so it usually IS unchanged — while the side collection
   *  still takes the row. A slot that landed after the film's last projection therefore had
   *  no event at all: 63 (film, venue) pairs in the UK and 33 in PL whose venue never
   *  reached the site. The double fan-out the old comment feared is what
   *  `MovieChangeStream` coalesces: events on one film share one queued re-read.
   *
   *  `onChange(filmId, applied)`: call `applied()` once the change is APPLIED, not merely
   *  queued — it is what moves the cursor's persisted resume position (see
   *  [[SideCollectionWatch]]).
   *
   *  `demand` bounds how far the cursor may run ahead of the caller's apply — the caller
   *  owns it, because the caller is what decides when an event is APPLIED (it hands the
   *  work to a queue rather than doing it in `onChange`). Impls that ring listeners
   *  synchronously have no backlog and can ignore it. */
  def watchApplied(onChange: (FilmId, () => Unit) => Unit,
                   demand:   ChangeStreamDemand = ChangeStreamDemand.unbounded): Option[AutoCloseable] = None

  /** [[watchApplied]] naming the changed ROW — its composite `_id` ([[SlotKeyed.idOf]]) — where
   *  the store knows it, so a caller can tell which of a film's rows moved; else the film id, as
   *  [[watchApplied]] does ([[SlotKeyed.filmIdOf]] reads both). */
  def watchRowsApplied(onChange: (String, () => Unit) => Unit, demand: ChangeStreamDemand): Option[AutoCloseable] =
    watchApplied((film, applied) => onChange(film.value, applied), demand)

  def close(): Unit = ()
}

/**
 * [[SlotKeyedRows]] over a Mongo side collection's change cursor: both Mongo stores watch through
 * one [[SideCollectionWatch]] under their own persisted resume token, which `close` saves. Built here
 * from each store's parts, so the two wire their watch alike.
 *
 * @param collectionName the collection watched, which names its resume token too.
 * @param filmIdOf       the film a changed row belongs to.
 */
trait WatchedSlotKeyedRows[Dto: ClassTag](
  collectionName: String,
  filmIdOf:       Dto => FilmId,
  resumeTokens:   ResumeTokenStore,
  metrics:        SideCollectionChangeMetrics,
  decodeFailures: DecodeFailureMetrics,
  stopwatch:      tools.Stopwatch
) extends SlotKeyedRows {
  /** The collection watched; `None` (no database) watches nothing. */
  protected def watchedCollection: Option[MongoCollection[Dto]]

  private val resumeToken = new ChangeStreamResumeToken(ChangeStreamId(collectionName), resumeTokens, stopwatch)

  private lazy val changes: Option[SideCollectionWatch[Dto]] =
    watchedCollection.map(c => new SideCollectionWatch(collectionName, c, filmIdOf, resumeToken, metrics, decodeFailures, stopwatch))

  override def watchApplied(onChange: (FilmId, () => Unit) => Unit, demand: ChangeStreamDemand): Option[AutoCloseable] =
    changes.map(_.watch((rowId, applied) => onChange(SlotKeyed.filmIdOf(rowId), applied), demand))

  override def watchRowsApplied(onChange: (String, () => Unit) => Unit, demand: ChangeStreamDemand): Option[AutoCloseable] =
    changes.map(_.watch(onChange, demand))

  override def close(): Unit = resumeToken.save(ResumeTokenSave.Now)
}

/**
 * The addressing shape shared by every side collection split out of `movies` and
 * keyed per cinema slot — [[ScreeningsRepository]] (`screenings`, showtimes) and
 * [[SlotsRepository]] (`movie_slots`, the SourceData metadata).
 *
 * Both store one row per `(filmId, slotKey)` under a composite `_id`, index `filmId`
 * for per-film reads, and prune stale slots with the same `$nin` predicate. Keeping
 * that in ONE place is what stops the two drifting: a change to how a composite id is
 * formed or parsed has to stay consistent across them, and the `$nin: []` edge case
 * below is load-bearing for both.
 */
object SlotKeyed {

  /** Non-printable separator, so a composite `_id` can never collide with a slot key
   *  (which itself uses `␟` between cinema and title). */
  val IdSep: Char = '\u001f'

  def idOf(filmId: FilmId, slotKey: String): String = s"$filmId$IdSep$slotKey"

  /** The `filmId` prefix of a composite `_id` — how a DELETE change event, which
   *  carries no post-image, recovers which film changed. */
  def filmIdOf(compositeId: String): FilmId = FilmId(compositeId.takeWhile(_ != IdSep))

  /** The slot-key suffix of a composite `_id` — [[idOf]]'s other half. */
  def slotKeyOf(compositeId: String): String = compositeId.drop(filmIdOf(compositeId).value.length + 1)

  /** The rows of one film at the venues named `cinemas` (`Cinema.displayName`s), in either side
   *  collection: an `_id` range per venue — a venue's slot keys are its name, `␟`, the title key —
   *  served by the `_id` index, so a change at one venue of a wide film reads that venue's rows. */
  def atCinemasFilter(filmId: FilmId, cinemas: Set[String]): Bson =
    if (cinemas.isEmpty) Filters.in("_id", Seq.empty[String]*) // matches nothing; an empty `$or` the server refuses
    else Filters.or(cinemas.toSeq.map(cinema => prefixRange("_id", idOf(filmId, s"$cinema${models.CinemaShowing.Separator}")))*)

  /** Every string starting with `prefix`, as an index range: from the prefix up to (excluding) the
   *  prefix with its last character's successor — Mongo orders strings by their UTF-8 bytes, which
   *  is code-point order, so no continuation of the prefix (an astral character's included, which
   *  a `prefix + '\uffff'` bound left out) sorts past it. `prefix` ends in an ordinary BMP character. */
  private def prefixRange(field: String, prefix: String): Bson = {
    val last = prefix.lastOption.filter(c => c != Char.MaxValue && !c.isSurrogate)
      .getOrElse(throw new IllegalArgumentException(s"a prefix range needs a BMP last character: $prefix"))
    Filters.and(Filters.gte(field, prefix), Filters.lt(field, s"${prefix.dropRight(1)}${(last + 1).toChar}"))
  }

  /** Whether `slotKey` is a slot at one of `cinemas` — [[atCinemasFilter]] for rows already in hand. */
  def isAtCinemas(slotKey: String, cinemas: Set[String]): Boolean = {
    val sep = slotKey.indexOf(models.CinemaShowing.Separator)
    sep >= 0 && cinemas.contains(slotKey.substring(0, sep))
  }

  /** Every stored row of one film, in either side collection — the per-film read/delete
   *  predicate. Shared so a caller that reaches a side collection directly (the staging
   *  fold, which deletes `movies` rows inside its own transaction and must take their
   *  slots + screenings with them) keys on the same field as the repositories do. */
  def filmFilter(filmId: FilmId): Bson = Filters.eq("filmId", filmId.value)

  /** The rows of `incoming` a write actually has to make — the ones whose stored value differs,
   *  plus the ones with no stored row at all.
   *
   *  `replaceFilm` is film-wide in both side collections, but its CALLERS' change is not: one
   *  venue re-scrapes, its own row moves, the film's whole map therefore differs, and every
   *  other row of the film is rewritten with nothing but a fresh `updatedAt`. In `screenings`
   *  that is not merely a wasted write — the row lands in the oplog, rings that collection's
   *  change stream, and buys `ReadModelProjector` a stitch read plus a full projection OF THE
   *  SAME FILM. Measured on prod 2026-09-04: a newly-folded German release attached to 298
   *  venues produced six bursts of 298 writes, 297 of them redundant, consecutive versions of a
   *  row differing only in `updatedAt`. `movie_slots` has its own cursor on the same projector
   *  now (see [[SideCollectionWatch]]), so a redundant row there buys the same projection — and
   *  the rows are whole `SourceData` documents (title, synopsis, cast, poster), so it is MORE
   *  bytes, on the same film, at the same rate.
   *
   *  An [[FilmRowsRead.Unseen]] read returns EVERYTHING: a read that did not see the film cannot say
   *  which of its rows are unchanged, and writing a row that did not need it is the harmless
   *  direction — skipping one that did is not. Same convention as `reStitchChecked`.
   *
   *  Pure, so the rule both guards rest on is unit-tested without a Mongo. */
  def changedRows[A](stored: Map[String, A], read: FilmRowsRead, incoming: Map[String, A]): Map[String, A] =
    if (read == FilmRowsRead.Unseen) incoming else incoming.filter { case (k, v) => !stored.get(k).contains(v) }

  /** The stored rows of `filmId` that `keep` no longer names — the DELETE half of a
   *  `replaceFilm`, as ONE server-side predicate rather than a read plus a delete per
   *  stale slot.
   *
   *  Keys on the `filmId` + `slotKey` FIELDS rather than re-deriving the composite
   *  `_id`, so it stays unambiguous even for a `filmId` that itself contains [[IdSep]].
   *
   *  `keep` EMPTY yields `$nin: []` — nothing is a member of the empty set, so it
   *  matches EVERY row of the film. An empty slot map therefore clears the film
   *  exactly as a "delete every key the read returned" loop did. This predicate is the
   *  only thing standing between a whole-record write and a film's stored rows, so it
   *  is unit-tested directly. */
  def staleSlotsFilter(filmId: FilmId, keep: Set[String]): Bson =
    Filters.and(Filters.eq("filmId", filmId.value), Filters.nin[String]("slotKey", keep.toSeq*))

  /** [[SlotKeyedRows.filmIdsChecked]] for a Mongo side collection: a `$group` on `filmId`,
   *  which the `filmId` index serves as a DISTINCT_SCAN, so neither the documents nor the
   *  showtimes they carry cross the wire. Shared by both Mongo stores so the two cannot
   *  answer the sweep's question differently. A failed read is logged through `warn` under the
   *  caller's label. */
  def distinctFilmIdsChecked[T](c: MongoCollection[T], label: String, warn: String => Unit): tools.ReadOutcome[Set[FilmId]] =
    logged(tools.MongoRead(60.seconds)(c.aggregate[Document](Seq(Aggregates.group("$filmId"))).batchSize(tools.MongoReplies.Default).toFuture())
      .map(_.flatMap(idOfDoc).map(FilmId(_)).toSet), s"$label.filmIds", warn)

  def logged[A](read: tools.ReadOutcome[A], what: String, warn: String => Unit): tools.ReadOutcome[A] = {
    read match {
      case tools.ReadOutcome.Failed(cause) => warn(s"$what failed: ${cause.explain} — reporting the read as failed.")
      case _                 => ()
    }
    read
  }

  /** [[SlotKeyedRows.rowIdsChecked]] for a Mongo side collection: the `_id`s alone, projected
   *  server-side, so the showtimes never cross the wire. Same failure contract as
   *  [[distinctFilmIdsChecked]]. */
  def rowIdsChecked[T](c: MongoCollection[T], label: String, warn: String => Unit,
                       paging: Paging): tools.ReadOutcome[Set[String]] =
    projectedRowsChecked(c, s"$label.rowIds", warn, paging, Projections.include("_id")).map(_.flatMap(idOfDoc).toSet)

  /** [[SlotKeyedRows.existingRowIdsChecked]] for a Mongo side collection: `_id $in`, `_id`s only,
   *  a thousand ids a read — an index lookup per id, whatever the rows hold. */
  def existingRowIdsChecked[T](c: MongoCollection[T], ids: Set[String], label: String,
                               warn: String => Unit): tools.ReadOutcome[Set[String]] =
    logged(ids.toSeq.sorted.grouped(1000).foldLeft[tools.ReadOutcome[Set[String]]](tools.ReadOutcome.Answered(Set.empty)) { (found, batch) =>
      found.flatMap(soFar => tools.MongoRead(30.seconds)(
        c.find[Document](Filters.in("_id", batch*)).projection(Projections.include("_id")).batchSize(tools.MongoReplies.Default).toFuture())
        .map(docs => soFar ++ docs.flatMap(idOfDoc)))
    }, s"$label.existingRowIds", warn)

  /** How many films one side-collection read asks for. A 200-film page of US screenings was
   *  one `$in` read of ~1.4 s — 16.7 s of the boot hydrate's 20.4 s — decoded on one driver
   *  thread; in pieces this size the reads run side by side. */
  val FilmsPerRead = 50

  /** Every row of the films in `filmIds`, read [[FilmsPerRead]] films a query with every query
   *  in flight at once, plus whether EVERY read succeeded — one failed piece fails the whole
   *  answer, as the single read it replaces did, so a caller never prunes on a partial one. */
  def rowsForFilmsChecked[T](filmIds: Set[FilmId], label: String, warn: String => Unit)
                            (find: Seq[FilmId] => Future[Seq[T]]): tools.ReadOutcome[Seq[T]] =
    if (filmIds.isEmpty) tools.ReadOutcome.Answered(Seq.empty)
    else {
      given ExecutionContext = ExecutionContext.parasitic
      logged(tools.MongoRead(60.seconds)(Future.sequence(filmIds.toSeq.grouped(FilmsPerRead).map(find).toSeq)).map(_.flatten),
        s"$label.findForFilms(${filmIds.size} film(s))", warn)
    }

  /** Each film's rows read one at a time, for a store with no batch read — failed when any one failed. */
  def eachFilm[A](filmIds: Set[FilmId])(read: FilmId => tools.ReadOutcome[Map[String, A]]): tools.ReadOutcome[Map[FilmId, Map[String, A]]] =
    filmIds.foldLeft[tools.ReadOutcome[Map[FilmId, Map[String, A]]]](tools.ReadOutcome.Answered(Map.empty)) { (soFar, id) =>
      soFar.flatMap(found => read(id).map(rows => if (rows.isEmpty) found else found + (id -> rows)))
    }

  /** A per-film read as the rows a write compares against and whether they are the whole truth:
   *  an unread film is no rows, NOT complete — so the write rewrites every row and deletes none. */
  def rowsOrNone[A](read: tools.ReadOutcome[Map[String, A]]): (Map[String, A], FilmRowsRead) =
    read.answered.fold((Map.empty[String, A], FilmRowsRead.Unseen))((_, FilmRowsRead.Seen))

  /** The stamped listing key's field, on both side collections. */
  val ListingKeyField = "listingKey"

  /** The indexes both side collections carry: `filmId` for the per-film reads and deletes, and
   *  `listingKey` for a read by listing. Best effort, like every index here: a
   *  store without one still answers, by a collection scan -- which is why one that
   *  could not be built is logged ([[tools.MongoIndex.ensure]]). */
  def ensureIndexes(database: org.mongodb.scala.MongoDatabase, collection: String, label: String): Unit =
    Seq("filmId", ListingKeyField).foreach(field =>
      tools.MongoIndex.ensure(database, collection, org.mongodb.scala.model.Indexes.ascending(field),
        new org.mongodb.scala.model.IndexOptions(), label, tools.Sleep.BlockingMillis))

  /** [[SlotKeyedRows.rowWrittenAtChecked]] for a Mongo side collection: `_id` + `updatedAt`
   *  projected server-side. A row with no `updatedAt` (none is written without one) reads as
   *  the epoch — as old as it gets, since nothing current could have written it. */
  def rowWrittenAtChecked[T](c: MongoCollection[T], label: String, warn: String => Unit,
                             paging: Paging): tools.ReadOutcome[Map[String, Instant]] =
    projectedRowsChecked(c, s"$label.rowWrittenAt", warn, paging, Projections.include("_id", "updatedAt")).map(_.flatMap(writtenAtOf).toMap)

  /** How a whole-collection read of a side collection pages — the store's own keyset page
   *  size and retry budget. */
  final case class Paging(batchSize: Int, attempts: Int, backoff: FiniteDuration)

  private def writtenAtOf(d: Document): Option[(String, Instant)] =
    idOfDoc(d).map(_ -> d.get("updatedAt").collect { case at if at.isDateTime =>
      Instant.ofEpochMilli(at.asDateTime.getValue) }.getOrElse(Instant.EPOCH))

  private def idOfDoc(d: Document): Option[String] =
    d.get("_id").collect { case id if id.isString => id.asString.getValue }

  /** Every row of `c`, `projection` only, read in keyset pages ([[KeysetScan]]) — never one
   *  unbounded `find()`, the shape that overflowed the async driver's completion chain on
   *  `movies` and then `screenings`. An incomplete scan is a failed read. */
  private def projectedRowsChecked[T](c: MongoCollection[T], label: String, warn: String => Unit,
                                      paging: Paging, projection: Bson): tools.ReadOutcome[Seq[Document]] = {
    val buf = Vector.newBuilder[Document]
    val complete = KeysetScan.scan[Document](
      label          = label,
      batchSize      = paging.batchSize,
      maxAttempts    = paging.attempts,
      initialBackoff = paging.backoff,
      keyOf          = d => idOfDoc(d).getOrElse(throw new IllegalStateException(s"$label: a row whose _id is not a string")),
      fetchPage      = (afterId, limit) => Await.result(
        c.find[Document](afterId.fold(Filters.empty())(Filters.gt("_id", _))).projection(projection)
          .sort(org.mongodb.scala.model.Sorts.ascending("_id")).limit(limit).batchSize(tools.MongoReplies.Default).toFuture(), 60.seconds),
      onIncomplete   = exception =>
        warn(s"$label failed: ${exception.getClass.getSimpleName}: ${exception.getMessage} — " +
          "reporting the read as incomplete.")
    )(buf ++= _)
    complete.collected(buf.result())
  }

  /** A bulk delete's ids as its failure line names them: the ids themselves when there are a
   *  few (the line then says WHICH film), a count otherwise. */
  private def sample(ids: Set[?], noun: String): String =
    if (ids.sizeIs <= 3) ids.toSeq.map(_.toString).sorted.mkString(", ") else s"${ids.size} ${noun}s"

  /** [[SlotKeyedRows.deleteRows]] for a Mongo side collection: one `_id $in` delete. A
   *  failure is logged and counted through [[RepositoryWrite]] and reported as 0 rows. */
  def deleteRows[T](c: MongoCollection[T], ids: Set[String], collection: String,
                    metrics: RepositoryWriteMetrics, logger: play.api.Logger): Long =
    if (ids.isEmpty) 0L
    else RepositoryWrite.guarded(collection, "deleteRows", s"$collection.deleteRows(${sample(ids, "row")})", metrics, logger)(
      Await.result(c.deleteMany(Filters.in("_id", ids.toSeq*)).toFuture(), 60.seconds).getDeletedCount)(_ => 0L)

  /** [[SlotKeyedRows.deleteFilms]] for a Mongo side collection: one `filmId $in` delete.
   *  Best-effort like every other side-collection write — a failure is logged and counted
   *  through [[RepositoryWrite]] and reported as 0 rows. An empty set writes nothing. */
  def deleteFilms[T](c: MongoCollection[T], filmIds: Set[FilmId], collection: String,
                     metrics: RepositoryWriteMetrics, logger: play.api.Logger): Long =
    if (filmIds.isEmpty) 0L
    else RepositoryWrite.guarded(collection, "deleteFilms", s"$collection.deleteFilms(${sample(filmIds, "film")})", metrics, logger)(
      Await.result(c.deleteMany(Filters.in("filmId", filmIds.toSeq*)).toFuture(), 60.seconds).getDeletedCount)(_ => 0L)
}

/** Whether a per-film read of a side collection's rows saw the film: what a write comparing against them may trust. */
enum FilmRowsRead {
  /** The read answered: its rows are the film's stored rows. */
  case Seen
  /** The read did not answer: no rows say nothing of what is stored. */
  case Unseen
}
