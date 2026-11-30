package services.movies

import java.time.Clock

import scala.concurrent.Await
import scala.concurrent.duration.*

import org.bson.BsonDocument
import org.mongodb.scala.model.Filters
import org.mongodb.scala.{MongoCollection, MongoDatabase, SingleObservableFuture}
import services.evidence.LatestTitleYear
import services.titles.TitleNormalizer
import tools.{MonotonicStampSequence, Stopwatch}

/**
 * How a [[MongoMovieRepository]] is put together from the store's configuration: the `movies` collection (its
 * indexes built on first use), the side stitch, keyset pages and stitched scan under the reads, the whole-record
 * upsert and in-place update under the writes, and the stamp sequence both the writes and the change feed share.
 * The repository itself takes its parts built, so nothing in it constructs a collaborator.
 *
 * `repository` is the plain store; `watched` mixes in the change stream ([[MongoMovieChangeFeed]]) for a store
 * that serves consumers who watch it. Both take the same configuration:
 *
 *  - `sharedDb`: the database, handed in by the composition root (a `MongoConnection`'s, whose client this class
 *    borrows and never closes). `None` (no Mongo configured, or the connection failed) leaves the store disabled.
 *  - `clock`: every `updatedAt` is a stamp from one strictly increasing sequence over it, never a bare reading.
 *  - `stopwatch`: the corpus scan's timings (and the change stream's resume-token throttle and decoder log).
 *  - `findAllBatchSize`: the cursor page size of the keyset-paged corpus scan — the cap on how many rows any ONE
 *    cursor delivers before the next `_id`-keyset page. Bounds the async driver's synchronous read-completion depth
 *    so a full-corpus read can't StackOverflow, and for `foreachRecord` caps heap. Injectable so tests can force
 *    multiple pages with a handful of rows.
 *  - `foreachRecordBatchAttempts` / `foreachRecordBatchBackoff`: the per-batch retry budget of the scan; a batch
 *    that fails transiently is retried with backoff before the whole scan is declared incomplete.
 *  - `screenings`: showtimes live in the separate `screenings` collection, not embedded in the `movies` document.
 *    Wiring it turns the split ON: `movies` is written WITHOUT showtimes, reads stitch them back, and a `screenings`
 *    change is fanned out as a stitched record. `None` keeps the plain embedded shape (maintenance scripts/tests).
 *  - `slots`: the per-cinema SourceData slots, split out of `movies.sourceData` into `movie_slots` (see
 *    [[SlotsRepository]]). Wiring it turns on DUAL WRITE only; `None` writes nothing extra.
 *  - `normalizer`: the country whose rules derive a row's `_id`. REQUIRED, not defaulted: a silent fallback on a
 *    production persistence path is the 2026 incident.
 *  - `writeMetrics`: where a write that THREW is counted — see [[WriteOutcome]].
 *  - `decodeFailures`: where a `movies` document the codec could not decode is counted.
 *  - `onClose`: run when the store closes — for an owner of the connection that is not the composition root (a script).
 *  - `dottedReplaceRead`: wraps the read of the stored document the dotted-name fallback of [[InPlaceMovieUpdate]]
 *    patches — a seam a spec uses to land another write between that read and the replace; production passes none.
 */
object MongoMovies {
  /** The read of the stored document the dotted-name fallback patches, from a collection and an `_id`. */
  type DottedReplaceRead = (MongoCollection[StoredMovieDto], String) => Option[InPlaceMovieUpdate.ReadDocument]

  def repository(
    sharedDb:                   Option[MongoDatabase],
    clock:                      Clock,
    stopwatch:                  Stopwatch,
    findAllBatchSize:           Int                         = 200,
    foreachRecordBatchAttempts: Int                         = 4,
    foreachRecordBatchBackoff:  FiniteDuration              = 500.millis,
    screenings:                 Option[ScreeningsRepository] = None,
    slots:                      Option[SlotsRepository]      = None,
    normalizer:                 TitleNormalizer,
    writeMetrics:               RepositoryWriteMetrics       = RepositoryWriteMetrics.noop,
    decodeFailures:             DecodeFailureMetrics         = DecodeFailureMetrics.noop,
    dottedReplaceRead:          DottedReplaceRead => DottedReplaceRead = identity,
    onClose:                    () => Unit                   = () => ()
  ): MongoMovieRepository = {
    val parts = assemble(sharedDb, clock, stopwatch, findAllBatchSize, foreachRecordBatchAttempts, foreachRecordBatchBackoff,
      screenings, slots, normalizer, writeMetrics, decodeFailures, dottedReplaceRead)
    new MongoMovieRepository(parts.reads, parts.writes, screenings, slots, normalizer, onClose)
  }

  def watched(
    sharedDb:                   Option[MongoDatabase],
    clock:                      Clock,
    stopwatch:                  Stopwatch,
    findAllBatchSize:           Int                         = 200,
    foreachRecordBatchAttempts: Int                         = 4,
    foreachRecordBatchBackoff:  FiniteDuration              = 500.millis,
    screenings:                 Option[ScreeningsRepository] = None,
    slots:                      Option[SlotsRepository]      = None,
    normalizer:                 TitleNormalizer,
    writeMetrics:               RepositoryWriteMetrics       = RepositoryWriteMetrics.noop,
    decodeFailures:             DecodeFailureMetrics         = DecodeFailureMetrics.noop,
    dottedReplaceRead:          DottedReplaceRead => DottedReplaceRead = identity,
    resumeTokens:               ResumeTokenStore                    = ResumeTokenStore.Ephemeral,
    changeStreamMetrics:        ChangeStreamMetrics                 = ChangeStreamMetrics.noop,
    screeningsMetrics:          ScreeningsMetrics                   = ScreeningsMetrics.noop,
    slotsMetrics:               SideCollectionChangeMetrics         = SideCollectionChangeMetrics.noop,
    changeDemandWindow:         Int                                 = ChangeStreamDemand.DefaultWindow,
    changeDebounce:             Option[MovieChangeStream.Debounce]  = None,
    onClose:                    () => Unit                          = () => ()
  ): MongoMovieRepository & MongoMovieChangeFeed = {
    val parts = assemble(sharedDb, clock, stopwatch, findAllBatchSize, foreachRecordBatchAttempts, foreachRecordBatchBackoff,
      screenings, slots, normalizer, writeMetrics, decodeFailures, dottedReplaceRead)
    new MongoMovieRepository(parts.reads, parts.writes, screenings, slots, normalizer, onClose) with MongoMovieChangeFeed(parts.collection(), screenings, slots, parts.stamps, clock, stopwatch, decodeFailures, parts.reads.readVenues,
      resumeTokens, changeStreamMetrics, screeningsMetrics, slotsMetrics, changeDemandWindow, changeDebounce)
  }

  /** What the store is built from: the collection and the pieces over it, and the stamp sequence the writes and
   *  the change feed share. */
  private final case class Parts(
    collection: () => Option[MongoCollection[StoredMovieDto]],
    reads:      MongoMovieReads,
    writes:     MongoMovieWrites,
    stamps:     MonotonicStampSequence
  )

  private def assemble(
    sharedDb:                   Option[MongoDatabase],
    clock:                      Clock,
    stopwatch:                  Stopwatch,
    findAllBatchSize:           Int,
    foreachRecordBatchAttempts: Int,
    foreachRecordBatchBackoff:  FiniteDuration,
    screenings:                 Option[ScreeningsRepository],
    slots:                      Option[SlotsRepository],
    normalizer:                 TitleNormalizer,
    writeMetrics:               RepositoryWriteMetrics,
    decodeFailures:             DecodeFailureMetrics,
    dottedReplaceRead:          DottedReplaceRead => DottedReplaceRead
  ): Parts = {
    given LatestTitleYear = LatestTitleYear(clock)
    val logger = play.api.Logger(classOf[MongoMovieRepository])
    // Lazy so constructing the store touches no server: the index builds run on first use.
    lazy val collection: Option[MongoCollection[StoredMovieDto]] = sharedDb.map(MovieIndexes.open)
    val stamps = new MonotonicStampSequence(clock)
    val stitch = new MovieSideStitch(screenings, slots, normalizer, logger)
    val pages  = new MoviesKeysetPages(findAllBatchSize, foreachRecordBatchAttempts, foreachRecordBatchBackoff, decodeFailures)
    val scan   = new StitchedCorpusScan(collection, pages, stitch, normalizer, stopwatch, logger)
    val reads  = new MongoMovieReads(collection, stitch, pages, scan, normalizer, logger)
    val writes = new MongoMovieWrites(collection, screenings, slots, ScreeningsSplit.slotsForStorage(screenings.isDefined), stamps, writeMetrics,
      dottedReplaceRead(storedDocument(normalizer)), logger)
    Parts(() => collection, reads, writes, stamps)
  }

  /** The stored document the dotted-name fallback patches, decoded under the store's title rules. */
  private def storedDocument(normalizer: TitleNormalizer)(using LatestTitleYear): DottedReplaceRead = (c, id) =>
    Option(Await.result(c.withDocumentClass[BsonDocument]().find(Filters.eq("_id", id)).first().toFuture(), 10.seconds))
      .map(whole => InPlaceMovieUpdate.ReadDocument(StoredMovieDto.toDomain(
        c.codecRegistry.get(classOf[StoredMovieDto]).decode(new org.bson.BsonDocumentReader(whole), org.bson.codecs.DecoderContext.builder().build()),
        normalizer).record, whole))
}
