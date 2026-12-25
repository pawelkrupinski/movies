package services.movies

import com.mongodb.client.model.changestream.FullDocument
import models.{FilmId, StoredMovieRecord}
import org.bson.BsonDocument
import org.mongodb.scala.{Document, MongoCollection}
import services.evidence.LatestTitleYear
import tools.{ChangeStreamLiveness, MonotonicStampSequence}

/**
 * The `movies` store's change stream, mixed into a [[MongoMovieRepository]] that serves consumers
 * who watch it — [[MongoMovies.watched]], at the composition root. The repository is the persistence contract ([[MovieRepository]]); watching is a role of
 * its own ([[MovieChangeFeed]], CLAUDE.md "Interface segregation"), and a store nobody watches —
 * a script, a one-off read — is built without it and never opens a cursor.
 *
 * Mixed in rather than wired beside the store because the stream is the store's: every change
 * re-reads its film through the store's own stitched read, its catch-up floors come from the
 * same stamp sequence as the rows' `updatedAt` ([[ChangeStreamLiveness.now]]), and a consumer
 * that also writes (the cache) fences its writes under the same [[FilmWriteFence]]. Everything
 * else it needs is a parameter, handed over by [[MongoMovies.watched]].
 *
 * The subscription itself — shared cursor, fan-out, backpressure, resume token, reopen — is
 * [[MovieChangeStream]]'s; this trait builds one over the store and hands the consumers to it.
 * None on a disabled store, so every watch returns None and the caller relies on its periodic
 * backstop.
 *
 * @param collection the `movies` collection its cursor opens on (None on a disabled store).
 * @param screeningsStore the side collections the stream watches beside `movies`.
 * @param stamps the store's stamp sequence, the catch-up floors' source.
 * @param readVenues the stitched read of some venues' slots alone, for a change confined to them.
 * @param options the stream's own configuration ([[ChangeFeedOptions]]): where its resume token is kept, its metrics, its
 *        backpressure window and its debounce.
 */
trait MongoMovieChangeFeed(
  collection:          Option[MongoCollection[StoredMovieDto]],
  screeningsStore:     Option[SlotKeyedRows],
  slotsStore:          Option[SlotKeyedRows],
  stamps:              MonotonicStampSequence,
  clock:               java.time.Clock,
  stopwatch:           tools.Stopwatch,
  decodeFailures:      DecodeFailureMetrics,
  readVenues:          (FilmId, Set[models.Cinema]) => Option[VenueSlots],
  options:             ChangeFeedOptions
) extends MovieRepository with MovieChangeFeed {

  private val changeStream: Option[MovieChangeStream] = collection.map { c =>
    new MovieChangeStream(
      // The collection's own change stream, with post-images looked up (left undecoded: the stream decodes them).
      source              = (resumeAfter, observer) => {
        val base = c.watch[BsonDocument]().fullDocument(FullDocument.UPDATE_LOOKUP)
        resumeAfter.fold(base)(t => base.resumeAfter(Document(t))).subscribe(observer)
      },
      screenings          = screeningsStore,
      slots               = slotsStore,
      reread              = id => findByIdChecked(id)(using LatestTitleYear.of(clock)), // one read of the year per re-read (CLAUDE.md, "Read once")
      fence               = writeFence,
      // The `screenings` and `movie_slots` streams each persist their own sibling token.
      resumeToken         = options.moviesResumeToken(stopwatch),
      changeStreamMetrics = options.changeStreamMetrics,
      screeningsMetrics   = options.screeningsMetrics,
      slotsMetrics        = options.slotsMetrics,
      changeDemandWindow  = options.changeDemandWindow,
      clock               = clock,
      // On the store's stamp sequence: a catch-up floor and a row's `updatedAt` are strictly ordered.
      liveness            = ChangeStreamLiveness.opened(clock, Some(stamps)),
      // Decoded with the collection's own codecs; a document they refuse is counted and skipped.
      postImages          = ChangeEventDecoder.of[StoredMovieDto](ChangeStreamLiveness.Movies, c.documentClass, c.codecRegistry, decodeFailures, stopwatch),
      debounce            = options.changeDebounce,
      // Only where both side collections are split out is a venue readable alone.
      readVenues          = Option.when(screeningsStore.isDefined && slotsStore.isDefined)(readVenues), debounceScheduler = _root_.services.movies.MovieChangeApply.DebounceScheduler, retryScheduler = _root_.services.movies.MovieChangeApply.RetryScheduler)
  }

  /** Change events handed to the apply thread but not yet applied — see
   *  [[MovieChangeStream.applyBacklog]]; 0 on a disabled store. */
  def changeApplyBacklog: Int = changeStream.fold(0)(_.applyBacklog)

  override def watchChanges(
    onUpsert: StoredMovieRecord => Unit,
    onDelete: FilmId => Unit
  ): Option[AutoCloseable] = changeStream.map(_.watch(onUpsert, onDelete))

  override def watchChangesFenced(
    onUpsert: (StoredMovieRecord, Long) => Unit,
    onDelete: FilmId => Unit
  ): Option[AutoCloseable] = changeStream.map(_.watchFenced(onUpsert, onDelete))

  override def watchChangesWithVenues(
    onUpsert: StoredMovieRecord => Unit,
    onDelete: FilmId => Unit,
    onVenues: VenueSlots => VenueVerdict
  ): Option[AutoCloseable] = changeStream.map(_.watchFenced((film, _) => onUpsert(film), onDelete, (venues, _) => onVenues(venues)))

  override def watchChangesFencedWithVenues(
    onUpsert: (StoredMovieRecord, Long) => Unit,
    onDelete: FilmId => Unit,
    onVenues: (VenueSlots, Long) => VenueVerdict
  ): Option[AutoCloseable] = changeStream.map(_.watchFenced(onUpsert, onDelete, onVenues))

  override def attachChangesWithVenues(
    onUpsert: StoredMovieRecord => Unit,
    onDelete: FilmId => Unit,
    onVenues: VenueSlots => VenueVerdict
  ): Option[AutoCloseable] = changeStream.map(_.attachFenced((film, _) => onUpsert(film), onDelete, (venues, _) => onVenues(venues)))

  override def openChanges(): Unit = changeStream.foreach(_.open())

  /** Whether the single shared change-stream cursor is currently running — for
   *  diagnostics/tests (it starts on the first listener, stops after the last). */
  def isWatchingChangeStream: Boolean = changeStream.exists(_.isWatching)

  override def changeStreamLiveness: ChangeStreamLiveness = changeStream.fold(unwatchedLiveness)(_.liveness)

  /** A disabled store's: no cursor, nothing ever delivered. */
  private lazy val unwatchedLiveness: ChangeStreamLiveness = ChangeStreamLiveness.unwatched(clock)
  override def heldChanges: Int           = changeStream.fold(0)(_.held)
  override def releaseHeldChanges(): Unit = changeStream.foreach(_.releaseHeld())

  /** The subscription torn down for good — its final resume positions persisted — before the store. */
  abstract override def close(): Unit = { changeStream.foreach(_.close()); super.close() }
}
