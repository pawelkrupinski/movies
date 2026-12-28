package modules.moviestore

import scala.concurrent.Await
import scala.concurrent.duration.*

import org.bson.BsonDocument
import org.mongodb.scala.model.Filters
import org.mongodb.scala.{MongoCollection, MongoDatabase, SingleObservableFuture}
import services.evidence.LatestTitleYear
import services.movies.{ChangeFeedOptions, InPlaceMovieUpdate, MongoMovieChangeFeed, MongoMovieReads, MongoMovieRepository,
  MongoMovieWrites, MovieIndexes, MovieSideStitch, MoviesKeysetPages, ScreeningsSplit, StitchedCorpusScan, StoredMovieDto}
import services.titles.TitleNormalizer
import tools.MonotonicStampSequence

/**
 * How a [[MongoMovieRepository]] is put together from the store's configuration: the `movies` collection (its
 * indexes built on first use), the side stitch, keyset pages and stitched scan under the reads, the whole-record
 * upsert and in-place update under the writes, and the stamp sequence both the writes and the change feed share.
 * The repository itself takes its parts built, so nothing in it constructs a collaborator.
 *
 * `repository` is the plain store; `watched` mixes in the change stream ([[MongoMovieChangeFeed]], configured by
 * [[ChangeFeedOptions]]) for a store that serves consumers who watch it. Both take the same [[MovieStoreSources]]
 * and [[MovieStoreTuning]].
 */
object MongoMovies {
  private val ReadTimeout = 10.seconds

  def repository(sources: MovieStoreSources, tuning: MovieStoreTuning = MovieStoreTuning()): MongoMovieRepository = {
    val parts = assemble(sources, tuning)
    new MongoMovieRepository(parts.reads, parts.writes, sources.screenings, sources.slots, sources.normalizer, tuning.onClose)
  }

  def watched(
    sources: MovieStoreSources,
    tuning:  MovieStoreTuning  = MovieStoreTuning(),
    feed:    ChangeFeedOptions = ChangeFeedOptions(resumeTokens = _root_.services.movies.ResumeTokenStore.Ephemeral)
  ): MongoMovieRepository & MongoMovieChangeFeed = {
    val parts = assemble(sources, tuning)
    new MongoMovieRepository(parts.reads, parts.writes, sources.screenings, sources.slots, sources.normalizer, tuning.onClose)
      with MongoMovieChangeFeed(parts.collection(), sources.screenings, sources.slots, parts.stamps, sources.clock, sources.stopwatch,
        tuning.decodeFailures, parts.reads.readVenues, feed)
  }

  /** What the store is built from: the collection and the pieces over it, and the stamp sequence the writes and
   *  the change feed share. */
  private final case class Parts(
    collection: () => Option[MongoCollection[StoredMovieDto]],
    reads:      MongoMovieReads,
    writes:     MongoMovieWrites,
    stamps:     MonotonicStampSequence
  )

  private def assemble(sources: MovieStoreSources, tuning: MovieStoreTuning): Parts = {
    import sources.*
    import tuning.*
    val logger = play.api.Logger(classOf[MongoMovieRepository])
    // Lazy so constructing the store touches no server: the index builds run on first use.
    lazy val collection: Option[MongoCollection[StoredMovieDto]] = sharedDb.map(MovieIndexes.open)
    val stamps = new MonotonicStampSequence(clock)
    val stitch = new MovieSideStitch(screenings, slots, normalizer, logger)
    val pages  = new MoviesKeysetPages(findAllBatchSize, foreachRecordBatchAttempts, foreachRecordBatchBackoff, decodeFailures)
    val scan   = new StitchedCorpusScan(collection, pages, stitch, normalizer, stopwatch, logger)
    val reads  = new MongoMovieReads(collection, stitch, pages, scan, normalizer, logger)
    val slotsForStorage: Map[models.Source, models.SourceData] => Map[models.Source, models.SourceData] =
      if screenings.isDefined then ScreeningsSplit.stripShowtimes else identity
    val writes = new MongoMovieWrites(collection, screenings, slots, slotsForStorage, stamps, clock, writeMetrics,
      dottedReplaceRead(storedDocument(normalizer, clock)), logger)
    Parts(() => collection, reads, writes, stamps)
  }

  /** The stored document the dotted-name fallback patches, decoded under the store's title rules and the year `clock`
   *  says at the read (its one read: CLAUDE.md, "Read once"). */
  private def storedDocument(normalizer: TitleNormalizer, clock: java.time.Clock): MovieStoreTuning.DottedReplaceRead = (c, id) =>
    given LatestTitleYear = LatestTitleYear.of(clock)
    Option(Await.result(c.withDocumentClass[BsonDocument]().find(Filters.eq("_id", id)).first().toFuture(), ReadTimeout))
      .map(whole => InPlaceMovieUpdate.ReadDocument(StoredMovieDto.toDomain(
        c.codecRegistry.get(classOf[StoredMovieDto]).decode(new org.bson.BsonDocumentReader(whole), org.bson.codecs.DecoderContext.builder().build()),
        normalizer).record, whole))
}
