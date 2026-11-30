package integration

import tools.ChangeStreamLiveness

import models.{FilmId, StoredMovieRecord}

import tools.SpecClock.given

import tools.SpecTimeouts

import services.movies.ListedShowtimes

import services.movies.SingleCountryNormalizer.titleNormalizer

import models.{CharlieMonroe, CinemaCityKinepolis, CinemaCityKorona, CinemaCityPoznanPlaza, CinemaCityWroclavia, Helios, HeliosOstrowWlkp, KinoApollo, KinoBulgarska, KinoMuranow, KinoMuza, KinoPalacowe, MovieRecord, Multikino, Rialto, Showtime, Source, SourceData, Tmdb, ShowtimesDigest}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.mongodb.scala.{Document, MongoClient, SingleObservableFuture}
import org.mongodb.scala.model.Filters
import modules.moviestore.{MongoMovies, MovieStoreSources, MovieStoreTuning}
import services.movies.{ChangeFeedOptions, MongoMovieChangeFeed, ChangeStreamMetrics, MongoMovieRepository, ResumeTokenStore}
import tools.Eventually
import tools.Eventually.awaitStreamLive

import scala.concurrent.Await

/**
 * Live test of MovieRepository against real MongoDB Atlas. Requires MONGODB_URI
 * to be set in the environment. Skips otherwise so CI doesn't
 * fail without secrets.
 *
 * Runs in its own database (see `specDb`), dropped at the end, so nothing it writes
 * outlives it or meets a sibling spec's rows.
 */
class MovieRepositoryIntegrationSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  // THE SPEC'S OWN DATABASE. Most cases here open a change stream, and a stream watches its
  // whole collection: in the shared `it` database every sibling spec's write reaches it — and a
  // sibling's `screenings` row with no `filmId` once ENDED one (the 2026-09-24 flake that found
  // the undecodable-post-image bug, see `ChangeStreamMalformedDocumentIntegrationSpec`). Dropped
  // in `afterAll`.
  private val isolatedSpecDb     = tools.IsolatedMongoDatabase.open(mongoTarget, "movie-repository-spec")
  private val specDb = isolatedSpecDb.database
  private val repository = MongoMovies.watched(
    MovieStoreSources(
      Some(specDb),
      java.time.Clock.systemUTC(),
      normalizer = titleNormalizer,
      stopwatch = _root_.tools.Stopwatch.System))

  /** Poll `accounted` until it reaches `target` or `budgetMs` elapses — a named,
   *  self-documenting call at the two coalescing settle-loops that share this shape,
   *  over the one shared poll primitive (`Eventually.poll`) rather than each rolling
   *  its own `while`/`Thread.sleep`. Doesn't assert; the caller compares `accounted`
   *  against `target` itself, so its own `withClue` names what the shortfall means for
   *  that specific burst. */
  private def settleUntil(target: Int, budgetMs: Long = SpecTimeouts.Settle.toMillis)(accounted: => Int): Unit =
    Eventually.poll(budgetMs, pollMs = 50)(accounted >= target)

  /** Keep making `change(pass)` writes until `repo`'s cursor on `collection` has DELIVERED
   *  one. Each collection has its OWN cursor, opened asynchronously beside the others, so an
   *  event arriving on the `movies` cursor proves nothing about the `movie_slots` or
   *  `screenings` one: a side-collection write issued before ITS cursor reached the server is
   *  never delivered, and the latch waiting on it can only time out. `change` must write to
   *  `collection` (and differently each pass). */
  private def awaitCursorLive(repo: MongoMovieChangeFeed, collection: String)(change: Int => Unit): org.scalatest.Assertion =
    awaitStreamLive(s"a warm-up write on the $collection cursor",
      Eventually.poll(SpecTimeouts.Pace.toMillis)(repo.changeStreamLiveness.lastDelivered(collection).isDefined))(change)

  override protected def afterAll(): Unit = try repository.close() finally try isolatedSpecDb.drop() finally super.afterAll()

  "MovieRepository" should "be enabled when handed a database" in {
    repository.enabled shouldBe true
  }

  // The store's only door to Mongo is the database it is handed: with none it is disabled,
  // even though MONGODB_URI (set for this very spec) names a reachable server. It used to
  // read that variable and open a MongoClient of its own, behind the composition root.
  it should "stay disabled when handed no database, never opening its own connection" in {
    val unwired = MongoMovies.watched(
      MovieStoreSources(
        None,
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    try {
      unwired.enabled shouldBe false
      unwired.findAll() shouldBe empty
    } finally unwired.close()
  }

  it should "round-trip an MovieRecord: upsert → findAll → match" in {
    val sentinelTitle = "__integration-test-sentinel__"
    val sentinelYear  = Some(1900)
    val toStore = MovieRecord(
      imdbId         = Some("tt0000001"),
      imdbRating     = Some(7.5),
      metascore      = Some(80),
      filmwebUrl     = Some("https://www.filmweb.pl/film/Test-1900-1"),
      filmwebRating  = Some(7.2),
      rottenTomatoes = Some(91),
      tmdbId            = Some(424242),
      metacriticUrl     = Some("https://www.metacritic.com/movie/integration-test"),
      rottenTomatoesUrl = Some("https://www.rottentomatoes.com/m/integration_test"),
      data = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Integration Test")))
    )

    repository.upsert(sentinelTitle, sentinelYear, toStore)

    // Locate by imdbId, not title: the stored document no longer carries a `title`
    // column — `findAll` derives the display title from `sourceData`, and this
    // record has no cinema slot so the derived title is the sanitized _id, not
    // the raw sentinel. imdbId is the stable round-trip handle.
    val all   = repository.findAll()
    val found = all.find(r => r.record.imdbId.contains("tt0000001"))
    found should not be empty
    val e = found.get.record
    e.imdbId         shouldBe Some("tt0000001")
    e.imdbRating     shouldBe Some(7.5)
    e.metascore      shouldBe Some(80)
    e.originalTitle  shouldBe Some("Integration Test")
    e.filmwebUrl     shouldBe Some("https://www.filmweb.pl/film/Test-1900-1")
    e.filmwebRating  shouldBe Some(7.2)
    e.rottenTomatoes shouldBe Some(91)
    e.tmdbId            shouldBe Some(424242)
    e.metacriticUrl     shouldBe Some("https://www.metacritic.com/movie/integration-test")
    e.rottenTomatoesUrl shouldBe Some("https://www.rottentomatoes.com/m/integration_test")
  }

  // The keyset scan behind `findAll` is a plain `find` — unlike `findAllForListing`,
  // which defends server-side with `$ifNull: ["$sourceData", {}]`. So it was the path
  // that met the migration head-on: one `$unset` row in a batch threw
  // `Missing field: sourceData`, the batch failed all its retries, and the scan
  // reported INCOMPLETE — silently, since a failed scan only logs. Written against
  // the real `$unset` rather than a hand-built document so it tracks what
  // the 2026-07 slot migration actually left behind.
  it should "scan a film whose embedded sourceData the slot migration retired" in {
    val record = MovieRecord(
      imdbId = Some("tt0000078"),
      data   = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Retired Slots"))))
    repository.upsert("__integration-test-retired-slots__", Some(1903), record)

    Await.ready(
      specDb.getCollection("movies")
        .updateOne(Filters.eq("imdbId", "tt0000078"),
          org.mongodb.scala.model.Updates.unset("sourceData")).toFuture(),
      SpecTimeouts.Io)

    val found = repository.findAll().find(_.record.imdbId.contains("tt0000078"))
    found should not be empty
    found.get.record.data shouldBe Map.empty  // slots live in `movie_slots` now
  }

  it should "derive a migrated film's title from its movie_slots, not from the empty embedded map" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val split  = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    // The title a cinema reports, and the `_id` that title sanitizes to. The gap between
    // them is the whole point: recasing the id gives "Allyouneediskill", nothing like it.
    val title  = "All You Need Is Kill"
    val year   = Some(1909)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    try {
      // Written through the split repository, so the slots land in `movie_slots` and the
      // `movies` document is left with no `sourceData` of its own — the fully-migrated
      // shape every film converges to.
      split.upsert(title, year, MovieRecord(imdbId = Some("tt0000079"),
        data = Map[Source, SourceData](Multikino -> SourceData(title = Some(title),
          showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 2, 19, 0), None))))))
      withClue("premise — the film must be fully migrated for this to test anything: ")(
        slots.findForFilm(id).keySet shouldBe Set(Multikino.displayName))

      val found = split.findById(FilmId(id))
      withClue(s"stitched record: ${found.map(r => (r.title, r.record.data.keySet.map(_.displayName)))}\n") {
        found.map(_.record.data.keySet.map(_.displayName)) shouldBe Some(Set(Multikino.displayName))
        found.map(_.title) shouldBe Some(title)
      }
    } finally {
      slots.deleteFilm(id); scr.deleteFilm(id); split.delete(title, year)
    }
  }

  // `findAllForListing` is the /debug corpus-table read: it strips each source's
  // `showtimes` SERVER-SIDE (an aggregation, since `sourceData`'s dynamic cinema
  // keys defy a plain field-exclusion projection) so the ~58%-of-bytes showtimes
  // never cross the wire. This proves the aggregation strips them yet leaves the
  // rest intact AND still decodes through the normal codec — while `findById`
  // (the lazy per-row details path) keeps the showtimes.
  it should "drop showtimes in findAllForListing but keep them in findById" in {
    val title = "__integration-test-listing__"
    val year  = Some(1902)
    val slot  = SourceData(
      title     = Some("Listing Sentinel"),
      showtimes = Seq(
        Showtime(java.time.LocalDateTime.of(2026, 6, 1, 18, 30), Some("https://book/it-1")),
        Showtime(java.time.LocalDateTime.of(2026, 6, 1, 21, 0),  Some("https://book/it-2"))))
    repository.upsert(title, year, MovieRecord(imdbId = Some("tt0000011"), data = Map[Source, SourceData](Multikino -> slot)))

    val listing = new services.movies.MongoMovieListingReader(Some(specDb), None, titleNormalizer, java.time.Clock.systemUTC())
    val listed = listing.findAllForListing().find(_.record.imdbId.contains("tt0000011"))
    listed should not be empty
    val lslot = listed.get.record.cinemaData(Multikino)
    lslot.showtimes shouldBe empty                 // stripped server-side…
    lslot.title shouldBe Some("Listing Sentinel")  // …but the rest of the slot survives

    // The full-fidelity reads still carry the showtimes (the /debug details path).
    val full = repository.findById(listed.get.id) // imdbId tt0000011 — distinct from the casededupe sentinel
    full.flatMap(_.record.cinemaData.get(Multikino)).map(_.showtimes.size) shouldBe Some(2)
  }

  // The /debug live view needs the change stream to surface DELETEs (a merge
  // removes the losing row), not just upserts. A delete carries no post-image,
  // so the impl reads its `documentKey._id` — exercised here against a replica
  // set (CI starts Mongo as a single-node RS; `$changeStream` needs one),
  // the only shape this path is reachable in.
  it should "surface an out-of-band upsert AND delete (by _id) on the change stream" in {
    import java.util.concurrent.{CountDownLatch, TimeUnit}

    val title = "__integration-test-changestream__"
    val year  = Some(1901)
    val id    = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val gotUpsert = new CountDownLatch(1)
    val gotDelete = new CountDownLatch(1)

    val warmTitle = "__integration-test-changestream-warm__"
    val warmId    = StoredMovieRecord.keyFor(warmTitle, year, titleNormalizer)
    val gotWarm   = new CountDownLatch(1)

    val handle = repository.watchChanges(
      onUpsert = r   => r.id.value match {
        case `id`     => gotUpsert.countDown()
        case `warmId` => gotWarm.countDown()
        case _        => ()
      },
      onDelete = did => if (did.value == id) gotDelete.countDown()
    )
    handle should not be empty // requires a replica set (a single-node RS counts)

    try {
      // Not `Thread.sleep`: the cursor opens asynchronously, so a nap is a guess at
      // the window and a slow runner then looks exactly like the bug this catches.
      awaitStreamLive("a warm-up upsert", gotWarm.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
        repository.upsert(warmTitle, year, MovieRecord(imdbId = Some(f"tt900$pass%05d")))
      }
      repository.upsert(title, year, MovieRecord(imdbId = Some("tt0000099")))
      gotUpsert.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true

      repository.delete(title, year)
      gotDelete.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    } finally { repository.delete(warmTitle, year); handle.foreach(_.close()) }
  }

  // The change-stream apply does a blocking stitch read + the synchronized read-model
  // projection. Running that on the Mongo driver's Netty I/O event loops made the two
  // loops contend the projection monitor and busy-spin their wakeup eventfds (~24cc,
  // ~0 voluntary ctx-switches — proven on-box), flooring the worker's CPU credit. So
  // the fanout listeners must fire on the dedicated `movie-change-apply` thread, NEVER
  // on a Mongo I/O thread. Before the offload the listener ran on the driver thread
  // (nioEventLoop / epollEventLoop / InnocuousThread); this asserts it now doesn't.
  it should "apply change-stream events off the Mongo I/O loop, on the movie-change-apply thread" in {
    import java.util.concurrent.{CountDownLatch, TimeUnit}
    import java.util.concurrent.atomic.AtomicReference

    val title       = "__integration-test-apply-thread__"
    val year        = Some(1903)
    val id          = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val applied     = new CountDownLatch(1)
    val applyThread = new AtomicReference[String]("")

    val warmTitle = "__integration-test-applythread-warm__"
    val warmId    = StoredMovieRecord.keyFor(warmTitle, year, titleNormalizer)
    val gotWarm   = new CountDownLatch(1)

    val handle = repository.watchChanges(
      onUpsert = r => r.id.value match {
        case `id`     => applyThread.set(Thread.currentThread().getName); applied.countDown()
        case `warmId` => gotWarm.countDown()
        case _        => ()
      },
      onDelete = _ => ()
    )
    handle should not be empty
    try {
      awaitStreamLive("a warm-up upsert", gotWarm.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
        repository.upsert(warmTitle, year, MovieRecord(imdbId = Some(f"tt901$pass%05d")))
      }
      repository.upsert(title, year, MovieRecord(imdbId = Some("tt0000077")))
      applied.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      applyThread.get              should startWith ("movie-change-apply")
      applyThread.get.toLowerCase(java.util.Locale.ROOT)  should not include "eventloop"      // not a Netty I/O loop
      applyThread.get              should not include "InnocuousThread" // not the NIO2 async pool
      // Clean up the warm row like the other three do — a run killed before `afterAll`
      // otherwise strands it, which is what `beforeAll`'s purge exists for.
    } finally { repository.delete(warmTitle, year); handle.foreach(_.close()) }
  }

  // The worker attaches two change-stream consumers (MovieCache + ReadModelProjector).
  // They now share ONE underlying cursor (ChangeStreamFanout) instead of one cursor
  // each — the CPU optimization. Prove it against real Mongo: a single write reaches
  // BOTH listeners, and the shared cursor stays up until the LAST listener detaches.
  it should "feed two listeners from a single shared cursor, stopping it only when the last detaches" in {
    import java.util.concurrent.{CountDownLatch, TimeUnit}

    val title = "__integration-test-shared-cursor__"
    val year  = Some(1902)
    val id    = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val gotA  = new CountDownLatch(1)
    val gotB  = new CountDownLatch(1)

    val handleA = repository.watchChanges(r => if (r.id.value == id) gotA.countDown(), _ => ())
    val handleB = repository.watchChanges(r => if (r.id.value == id) gotB.countDown(), _ => ())
    handleA should not be empty
    handleB should not be empty
    repository.isWatchingChangeStream shouldBe true

    try {
      // Both consumers must be live, so warm up on a THIRD id both of them ignore and
      // wait for the repository's own delivery rather than napping.
      val warmTitle = "__integration-test-fanout-warm__"
      val gotWarm   = new CountDownLatch(1)
      val warmId    = StoredMovieRecord.keyFor(warmTitle, year, titleNormalizer)
      val warmHandle = repository.watchChanges(
        r => if (r.id.value == warmId) gotWarm.countDown(), _ => ())
      try awaitStreamLive("a warm-up upsert", gotWarm.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
        repository.upsert(warmTitle, year, MovieRecord(imdbId = Some(f"tt902$pass%05d")))
      } finally { repository.delete(warmTitle, year); warmHandle.foreach(_.close()) }
      repository.upsert(title, year, MovieRecord(imdbId = Some("tt0000077")))
      gotA.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true // one write reached BOTH consumers
      gotB.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true

      handleA.foreach(_.close())
      repository.isWatchingChangeStream shouldBe true // B still attached — cursor stays up
    } finally handleB.foreach(_.close())

    repository.isWatchingChangeStream shouldBe false // last listener gone — cursor stopped
  }

  // Resume-token persistence: the shared cursor reopens from the last persisted token
  // (a WORKER RESTART / terminal error) instead of "now", so writes that landed while
  // this process was DOWN are REPLAYED — closing the downtime gap the consumers' periodic
  // backstops (cache rehydrate / sweeper reconcile) exist for. Simulated with two repo
  // instances sharing the token collection: repo1 sees A then "dies"; B and C are written
  // while nothing watches; a fresh repo2 resumes from the token and replays B and C.
  it should "resume the change stream from the persisted token, replaying events missed while down" in {
    import java.util.concurrent.{ConcurrentHashMap, CountDownLatch, TimeUnit}
    import scala.jdk.CollectionConverters._

    // ITS OWN DATABASE. This is one of the few specs with a persistent `resumeTokens` store,
    // which watches the WHOLE `movies` collection and persists to the SHARED
    // `change_stream_tokens` collection — under `IntegrationTest / parallelExecution`
    // (many spec CLASSES run concurrently), a sibling spec's write to the shared
    // `movies` collection rings THIS cursor too (change streams have no server-side
    // schema filter; every delivered document is decoded before this spec's own
    // film-id filter ever runs), and a shape it doesn't expect fails the decode and
    // tears the cursor down. The sibling "drop invalidates a persisted token" test
    // below was isolated the same way for the same reason — this one and the
    // `screenings` resume test just below it were not, and both flaked in CI
    // (2026-09-16/18/19) with exactly that shape: a `SideCollectionWatch`/movies
    // change-stream decode failure, then unrelated specs sharing the runner's mongod
    // tripping on driver-session-pool errors in the same window. See
    // IsolatedMongoDatabase's own doc comment.
    tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "movies-resume-spec") { db =>
      val repo1   = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System),
        feed = ChangeFeedOptions(resumeTokens = ResumeTokenStore.in(Some(db))))
      val idA     = StoredMovieRecord.keyFor("__integration-test-resume-A__", Some(1909), titleNormalizer)
      val gotA    = new CountDownLatch(1)
      val handle1 = repo1.watchChanges(r => if (r.id.value == idA) gotA.countDown(), _ => ())
      handle1 should not be empty
      try {
        // A write that beats the cursor open is simply gone, and the resume assertion
        // below then fails for a reason that has nothing to do with resumption.
        val warmTitle = "__integration-test-resume-warm__"
        val warmId    = StoredMovieRecord.keyFor(warmTitle, Some(1909), titleNormalizer)
        val gotWarm   = new CountDownLatch(1)
        val warmHandle = repo1.watchChanges(
          r => if (r.id.value == warmId) gotWarm.countDown(), _ => ())
        try awaitStreamLive("a warm-up upsert", gotWarm.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
          repo1.upsert(warmTitle, Some(1909), MovieRecord(imdbId = Some(f"tt903$pass%05d")))
        } finally { repo1.delete(warmTitle, Some(1909)); warmHandle.foreach(_.close()) }
        repo1.upsert("__integration-test-resume-A__", Some(1909), MovieRecord(imdbId = Some("tt0000013")))
        gotA.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
        handle1.foreach(_.close()) // last listener gone → stopWatchingIfIdle force-saves the token (position: after A)

        // "Down": B and C land while nothing is watching the stream.
        repo1.upsert("__integration-test-resume-B__", Some(1909), MovieRecord(imdbId = Some("tt0000013")))
        repo1.upsert("__integration-test-resume-C__", Some(1909), MovieRecord(imdbId = Some("tt0000013")))

        // A fresh process (empty in-memory state) resumes from the persisted token.
        val repo2   = MongoMovies.watched(
          MovieStoreSources(
            Some(db),
            java.time.Clock.systemUTC(),
            normalizer = titleNormalizer,
            stopwatch = _root_.tools.Stopwatch.System),
          feed = ChangeFeedOptions(resumeTokens = ResumeTokenStore.in(Some(db))))
        val idB     = StoredMovieRecord.keyFor("__integration-test-resume-B__", Some(1909), titleNormalizer)
        val idC     = StoredMovieRecord.keyFor("__integration-test-resume-C__", Some(1909), titleNormalizer)
        val seen    = ConcurrentHashMap.newKeySet[String]()
        val gotBC   = new CountDownLatch(2)
        val handle2 = repo2.watchChanges(r => {
          val id = r.id.value
          if ((id == idB || id == idC) && seen.add(id)) gotBC.countDown()
        }, _ => ())
        try {
          // No fresh write: B and C are delivered purely by resuming past the token.
          gotBC.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
          seen.asScala should contain allOf (idB, idC)
        } finally { handle2.foreach(_.close()); repo2.close() }
      } finally repo1.close()
    }
  }

  // THE MIGRATION SHAPE — the one that took the read model down on 2026-08-29. A Mongo
  // dump-and-restore DROPS every collection, so a token persisted before the restore is
  // unusable: resuming from it replays into the drop (which invalidates the cursor), and
  // resuming from the invalidate token itself gets `ChangeStreamFatalError` (280) "cannot
  // resume stream; the resume token was not found". Both halves of the recovery are under
  // test here — recognising that the token must be discarded, and REOPENING the cursor
  // afterwards, which nothing used to do once the boot registrations were spent. Without
  // either, repo2's stream stays dead and D is never delivered: all three workers ran for
  // hours taking zero read-model projections and only prune deletes.
  it should "recover the change stream when a collection drop invalidated the persisted token" in {
    import java.util.concurrent.{CountDownLatch, TimeUnit}

    val client = MongoClient(mongoTarget.uri.value)
    // ⚠️ ITS OWN DATABASE, because this is the one spec in the module that DROPS
    // `movies` — and `IntegrationTest / parallelExecution` is true, so the drop
    // lands underneath whatever else is mid-transaction against that collection.
    // Mongo answers those with error 112 WriteConflict labelled
    // `TransientTransactionError`: "Unable to write to collection 'kinowo.movies'
    // due to catalog changes" in a sibling, or "namespace is already in use" when
    // the implicit re-create races. Both were seen on CI within a day, in two
    // DIFFERENT specs, neither of which does anything wrong — the drop below is the
    // whole cause. `FoldOnUnreadableRowSpec` pins `maxRetries = 1` to keep its read
    // counts meaningful, so it cannot even spend the retry that would absorb one.
    //
    // It also stops this spec writing `change_stream_tokens` in the SHARED database,
    // which a persistent `resumeTokens` store makes it do, and which other specs read.
    val db     = client.getDatabase(tools.RunScopedDatabaseName.fresh("kinowo_it_dropresume"))
    def clearToken(): Unit = Await.ready(
      db.getCollection("change_stream_tokens").deleteOne(Filters.eq("_id", "movies")).toFuture(), SpecTimeouts.Io)
    clearToken() // start clean → repo1 opens at "now", not a stale prior-run token

    val repo1     = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System),
      feed = ChangeFeedOptions(resumeTokens = ResumeTokenStore.in(Some(db))))
    val idA       = StoredMovieRecord.keyFor("__integration-test-dropped-A__", Some(1911), titleNormalizer)
    val warmTitle = "__integration-test-dropped-warm__"
    val warmId    = StoredMovieRecord.keyFor(warmTitle, Some(1911), titleNormalizer)
    val gotA      = new CountDownLatch(1)
    val gotWarm   = new CountDownLatch(1)
    val handle1   = repo1.watchChanges(r => r.id.value match {
      case `idA`    => gotA.countDown()
      case `warmId` => gotWarm.countDown()
      case _        => ()
    }, _ => ())
    handle1 should not be empty
    var writer: Thread = null
    try {
      // Established by DELIVERY. This spec's whole subject is a cursor that stops
      // delivering, so a nap that guessed the open window made a slow runner
      // indistinguishable from the bug being caught.
      awaitStreamLive("a warm-up upsert", gotWarm.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
        repo1.upsert(warmTitle, Some(1911), MovieRecord(imdbId = Some(f"tt901$pass%05d")))
      }
      repo1.upsert("__integration-test-dropped-A__", Some(1911), MovieRecord(imdbId = Some("tt0000025")))
      gotA.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      handle1.foreach(_.close()) // token now persisted at "just after A"
      repo1.close()

      // The restore: drop the watched collection out from under the saved token.
      Await.ready(db.getCollection(services.movies.MovieRepository.Collection).drop().toFuture(), SpecTimeouts.Io)

      val repo2 = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System),
        feed = ChangeFeedOptions(resumeTokens = ResumeTokenStore.in(Some(db))))
      val idD   = StoredMovieRecord.keyFor("__integration-test-dropped-D__", Some(1911), titleNormalizer)
      val gotD  = new CountDownLatch(1)
      val handle2 = repo2.watchChanges(r => if (r.id.value == idD) gotD.countDown(), _ => ())
      // Keep writing D while the cursor works its way through invalidate → clear → reopen,
      // so the assertion is "the stream came back", not "it came back within one write".
      // Each pass must CHANGE something. `upsert` skips a write that would store the
      // document Mongo already holds, so a loop re-writing ONE identical record produces a
      // single change event and then silence — and this test needs a STREAM of them, to
      // catch the cursor whenever it finishes working through invalidate → clear → reopen.
      // The moving field is arbitrary; that it moves is the point.
      val tick = new java.util.concurrent.atomic.AtomicInteger(0)
      writer = new Thread(() => try while (!Thread.currentThread().isInterrupted) {
        repo2.upsert("__integration-test-dropped-D__", Some(1911),
          MovieRecord(imdbId = Some("tt0000025"), imdbRating = Some(tick.incrementAndGet() / 10.0)))
        Thread.sleep(2000)
      } catch { case _: InterruptedException => () }) // the finally-interrupt is how this thread ends
      writer.setDaemon(true)
      try {
        writer.start()
        gotD.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      } finally { handle2.foreach(_.close()); repo2.close() }
    } finally {
      Option(writer).foreach(_.interrupt())
      // The whole database goes, which is every sentinel and the resume token with
      // it — nothing in here is shared with another spec any more.
      try Await.ready(db.drop().toFuture(), SpecTimeouts.Io) finally client.close()
    }
  }

  // The SCREENINGS stream now persists its own resume token too — the asymmetry that
  // kept the full reproject non-redundant: a showtime change writes only `screenings`, so
  // without this a restart (frequent on the worker) dropped the showtime edits made while
  // down and ONLY the projector's whole-corpus reproject caught them. Same two-instance
  // simulation as the movies test: repo1 sees slot A, then "dies"; slots B and C are written
  // while nothing watches; a fresh repo2 resumes from the token and replays B and C.
  it should "resume the screenings change stream from the persisted token, replaying showtime changes missed while down" in {
    import java.util.concurrent.{ConcurrentHashMap, CountDownLatch, TimeUnit}
    import java.time.LocalDateTime
    import services.movies.MongoScreeningsRepository
    import scala.jdk.CollectionConverters._

    // ITS OWN DATABASE — see the "movies" resume test above for why: this is the
    // other spec with a persistent `resumeTokens` store, watching the WHOLE `screenings`
    // collection, which a sibling spec's write under `IntegrationTest /
    // parallelExecution` can ring (and, if its shape doesn't decode, break). This
    // exact test flaked in CI (2026-09-19) with a `SideCollectionWatch` decode
    // failure ("Missing field: filmId") on this collection.
    tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "screenings-resume-spec") { db =>
      def at(h: Int): Seq[Showtime] = Seq(Showtime(LocalDateTime.of(2099, 1, 1, h, 0), bookingUrl = Some("https://book")))

      val filmA = "__it-screenings-resume-A__"
      val filmB = "__it-screenings-resume-B__"
      val filmC = "__it-screenings-resume-C__"
      val filmWarm = "__it-screenings-resume-warmup__"
      val repo1 = new MongoScreeningsRepository(Some(db), resumeTokens = ResumeTokenStore.in(Some(db)), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
      // SWEEP A PRIOR RUN'S ROWS BEFORE WRITING ANY, not only in the `finally`. The
      // slots below are written at FIXED hours, and since `5fb4f607e` the screenings
      // cursor does not ring for a row that did not move — so if a previous run died
      // between its writes and its cleanup (a cancelled CI run, which this repository
      // produces constantly), the identical re-write here is a no-op, no event is
      // owed, and `gotA` times out. That reads as a BROKEN RESUME, which is the one
      // bug this spec exists to catch.
      //
      // Same reasoning as the warm-up loop's fresh hour just below — a write this spec
      // depends on has to be a real change every time.
      Seq(filmA, filmB, filmC, filmWarm).foreach(repo1.deleteFilm)
      val gotA  = new CountDownLatch(1)
      val gotWarm = new CountDownLatch(1)
      val handle1 = repo1.watchApplied { (fid, applied) =>
        if (fid == filmWarm) gotWarm.countDown()
        if (fid == filmA) gotA.countDown()
        applied()
      }
      handle1 should not be empty
      try {
        // THE STREAM IS ESTABLISHED WHEN IT DELIVERS, NOT AFTER A FIXED NAP. This was
        // `Thread.sleep(1500)`, which is a guess about how long `watch` takes to open --
        // and a write that lands before the watcher is listening produces exactly the
        // failure a BROKEN RESUME produces (a latch that times out), so the one bug this
        // spec exists to catch is indistinguishable from a slow runner. Writing a warm-up
        // slot until one comes back proves the stream is live, and costs nothing once it is.
        // A FRESH HOUR EVERY PASS. The warm-up used to re-write the same showtime, which was
        // a change only the first time round — harmless while Mongo rang for byte-identical
        // rewrites too, and an infinite loop the moment it stopped. Each pass is now a real
        // change, so each has an event owed and the loop can actually converge.
        awaitStreamLive("a warm-up event, so nothing below is testing resumption",
                        gotWarm.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
          repo1.upsertSlot(filmWarm, "Multikino␟W", ListedShowtimes(at(pass % 23 + 1), None))
        }

        repo1.upsertSlot(filmA, "Multikino␟A", ListedShowtimes(at(10), None))
        gotA.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
        handle1.foreach(_.close()) // watcher gone → force-saves the token (position: after A)

        // "Down": B and C land while nothing is watching the screenings stream.
        repo1.upsertSlot(filmB, "Multikino␟B", ListedShowtimes(at(11), None))
        repo1.upsertSlot(filmC, "Multikino␟C", ListedShowtimes(at(12), None))

        // A fresh process (empty in-memory state) resumes from the persisted token.
        val repo2   = new MongoScreeningsRepository(Some(db), resumeTokens = ResumeTokenStore.in(Some(db)), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
        val seen    = ConcurrentHashMap.newKeySet[String]()
        val gotBC   = new CountDownLatch(2)
        val handle2 = repo2.watchApplied((fid, applied) => { if ((fid == filmB || fid == filmC) && seen.add(fid)) gotBC.countDown(); applied() })
        try {
          // No fresh write: B and C are delivered purely by resuming past the token.
          gotBC.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
          seen.asScala should contain allOf (filmB, filmC)
        } finally { handle2.foreach(_.close()); repo2.close() }
      } finally repo1.close()
    }
  }

  // THE MIGRATION SHAPE ON A SIDE COLLECTION. A dump-and-restore drops `screenings` too, and its cursor
  // (`SideCollectionWatch`) has its own token and its own reopen: resuming from a token taken before the
  // drop replays into the invalidate, the token must be cleared, and the cursor must come back at "now".
  // The `movies` half of this is the test above; without this one a screenings cursor that stayed dead
  // after a restore would leave every showtime change unprojected until the backstop or a restart.
  it should "recover the screenings change stream when a collection drop invalidated its persisted token" in {
    import java.time.LocalDateTime
    import java.util.concurrent.{CountDownLatch, TimeUnit}
    import services.movies.MongoScreeningsRepository
    tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "screenings-dropresume-spec") { db =>
      def at(h: Int): Seq[Showtime] = Seq(Showtime(LocalDateTime.of(2099, 1, 2, h, 0), bookingUrl = Some("https://book")))
      val filmWarm = "__it-screenings-drop-warmup__"
      val filmD    = "__it-screenings-drop-D__"
      val repo1    = new MongoScreeningsRepository(Some(db), resumeTokens = ResumeTokenStore.in(Some(db)), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
      val gotWarm  = new CountDownLatch(1)
      val handle1  = repo1.watchApplied { (fid, applied) => if (fid == filmWarm) gotWarm.countDown(); applied() }
      handle1 shouldBe defined
      try {
        awaitStreamLive("a warm-up event", gotWarm.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
          repo1.upsertSlot(filmWarm, "Multikino␟W", ListedShowtimes(at(pass % 23 + 1), None))
        }
        handle1.foreach(_.close()) // token persisted at "just after the warm-up"
      } finally repo1.close()

      // The restore: drop the watched collection out from under the saved token.
      Await.ready(db.getCollection(services.movies.ScreeningsRepository.Collection).drop().toFuture(), SpecTimeouts.Io)

      val repo2   = new MongoScreeningsRepository(Some(db), resumeTokens = ResumeTokenStore.in(Some(db)), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
      val gotD    = new CountDownLatch(1)
      val handle2 = repo2.watchApplied { (fid, applied) => if (fid == filmD) gotD.countDown(); applied() }
      try {
        // A fresh hour each pass: the cursor works through invalidate → clear → reopen on its backoff,
        // and only a stream of real changes can catch it whenever it is back.
        awaitStreamLive("a screenings change after the drop", gotD.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
          repo2.upsertSlot(filmD, "Multikino␟D", ListedShowtimes(at(pass % 23 + 1), None))
        }
      } finally { handle2.foreach(_.close()); repo2.close() }
    }
  }

  // End-to-end: the MovieCache now applies change-stream DELETES incrementally
  // (`applyDelete`), so a removed source row leaves the cache the moment the delete lands
  // — no waiting for the 30-min backstop rehydrate. Real stream against a replica set.
  it should "drop a MovieCache row when its source is deleted on the change stream" in {
    import services.movies.CaffeineMovieCache
    val db     = specDb
    val repo   = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    // The system clock on purpose: the Mongo repositories stamp with it too.
    val cache  = new CaffeineMovieCache(repo, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned)
    val title  = "__integration-test-cache-delete__"
    val year   = Some(1910)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    def present = cache.snapshot().exists(r => r.id.value == id)
    val warmTitle   = "__integration-test-cache-delete-warm__"
    val warmId      = StoredMovieRecord.keyFor(warmTitle, year, titleNormalizer)
    def warmPresent = cache.snapshot().exists(r => r.id.value == warmId)
    try {
      cache.start()
      // Established by DELIVERY, not by a nap. `applyUpsert` IS what is under test here,
      // so a cursor that opened after the write would fail this exactly the way a broken
      // apply does -- and the 15s `eventually` below would spend its whole budget first.
      awaitStreamLive("a warm-up upsert reaching the cache", Eventually.poll(SpecTimeouts.Pace.toMillis)(warmPresent)) { pass =>
        repo.upsert(warmTitle, year, MovieRecord(imdbId = Some(f"tt902$pass%05d")))
      }
      repo.upsert(title, year, MovieRecord(imdbId = Some("tt0000013")))
      Eventually.poll()(present) shouldBe true  // applied via the stream (applyUpsert)
      repo.delete(title, year)
      Eventually.poll()(!present) shouldBe true  // dropped via applyDelete, not the backstop
    } finally { cache.stop(); repo.delete(title, year); repo.delete(warmTitle, year) }
  }

  // The shared cursor's onNext feeds the change-stream stats sink (op + update-field
  // kind). Prove it fires against a real event with a recording sink.
  it should "record change-stream event stats onto the injected sink" in {
    import java.util.concurrent.{CountDownLatch, TimeUnit}
    val recorded = scala.collection.mutable.ListBuffer.empty[String]
    val sink = new ChangeStreamMetrics {
      def recordEvent(op: String): Unit        = recorded.synchronized(recorded += op)
      def recordUpdateKind(kind: String): Unit = ()
      def recordCoalescedChange(): Unit        = ()
    }
    val repo  = MongoMovies.watched(
      MovieStoreSources(
        Some(specDb),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System),
      feed = ChangeFeedOptions(changeStreamMetrics = sink))
    val title = "__integration-test-changestream-stats__"
    val year  = Some(1903)
    val id    = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val warmTitle = "__integration-test-changestream-stats-warm__"
    val warmId    = StoredMovieRecord.keyFor(warmTitle, year, titleNormalizer)
    val seen      = new CountDownLatch(1)
    val gotWarm   = new CountDownLatch(1)
    val handle = repo.watchChanges(r => r.id.value match {
      case `id`     => seen.countDown()
      case `warmId` => gotWarm.countDown()
      case _        => ()
    }, _ => ())
    handle should not be empty
    try {
      awaitStreamLive("a warm-up upsert", gotWarm.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
        repo.upsert(warmTitle, year, MovieRecord(imdbId = Some(f"tt903$pass%05d")))
      }
      // The warm-up's own events reached the sink too. Clearing keeps the assertion
      // below about THE WRITE UNDER TEST rather than about the warm-up that preceded it.
      recorded.synchronized(recorded.clear())
      repo.upsert(title, year, MovieRecord(imdbId = Some("tt0000012"))) // own sentinel — no collision with other specs' imdbId queries
      seen.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      recorded.synchronized(recorded.toList) should not be empty // an event was counted for the write
    } finally { handle.foreach(_.close()); repo.delete(warmTitle, year); repo.close() }
  }

  // …and the SECOND cursor's onNext feeds its own sink. This is the trigger the
  // dashboard could not see: `movie_change_events` counts only the `movies` cursor, so a
  // projection rate driven by screenings writes read as an unexplained 55:1 against its
  // own stated trigger (worker-de, 2026-09-04). Same shape as the movies test above,
  // because it is the same omission being closed.
  it should "record screenings change-stream event stats onto the injected sink" in {
    import java.util.concurrent.{CountDownLatch, TimeUnit}
    import java.time.LocalDateTime
    import services.movies.MongoScreeningsRepository

    val sink = new RecordingScreeningsMetrics
    val db     = specDb
    val repo   = new MongoScreeningsRepository(Some(db), metrics = sink, clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val film   = "__it-screenings-metrics__"
    val seen   = new CountDownLatch(1)
    val handle = repo.watchApplied((fid, applied) => { if (fid == film) seen.countDown(); applied() })
    handle should not be empty
    try {
      // Write until one comes back rather than napping at the stream — the same
      // establish-by-delivery rule the resume spec uses (`awaitStreamLive`), and each
      // attempt carries a DIFFERENT hour so every one of them is a genuine change with
      // an event to count.
      awaitStreamLive("an event to count", seen.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { hour =>
        repo.upsertSlot(film, "Multikino␟M", ListedShowtimes(Seq(Showtime(LocalDateTime.of(2099, 1, 1, hour % 24, 0), None)), None))
      }
      sink.events should be > 0
    } finally { handle.foreach(_.close()); repo.deleteFilm(film); repo.close() }
  }

  // THE CONTRACT `ScreeningsRepository.watch` HAS ALWAYS STATED — "a no-op write (unchanged
  // showtimes) does NOT ring" — asserted against the MONGO store, which was the one
  // implementation that did not honour it. `InMemoryScreeningsRepository` compares before it
  // rings; Mongo stamped a fresh `updatedAt` into every row it wrote, so a byte-identical
  // rewrite still reached the oplog and still rang. That is what turned one venue's changed
  // showtime into a rewrite of all 298 rows of a German release, and 298 projections of one
  // film (prod, 2026-09-04).
  //
  // NO SLEEP DECIDES THIS. A change stream delivers in oplog order, so the tripwire write —
  // a genuine change, made AFTER the redundant one — cannot arrive before an event the
  // redundant write would have produced. When the tripwire's ring lands, "nothing else
  // arrived" is a fact rather than a guess about timing.
  // A WIDE FILM'S CHANGES MUST NOT BUY ONE RE-PROJECTION EACH. The screenings cursor rings
  // once per (film, cinema slot), so a film that genuinely changes at every venue rings once
  // per venue — and every ring costs a blocking stitch read plus a full projection OF THE
  // SAME FILM. Dropping the redundant WRITES cannot help here: these rows really did move.
  // The apply re-reads the film's CURRENT state, so one read after a burst sees all of it.
  //
  // WHY THIS CANNOT REASONABLY FLAKE THE OTHER WAY. Each apply is a stitch read — a round
  // trip strictly heavier than the single-document write that triggered it — and the burst
  // is 80 writes deep before the stream has even delivered its first event. For the
  // assertion below to fail, the apply thread would have to complete 80 stitch reads in
  // less time than 80 sequential writes on the same connection took to land.
  it should "coalesce a burst of slot changes on one film into far fewer re-projections" in {
    import java.util.concurrent.{CountDownLatch, TimeUnit}
    import java.util.concurrent.atomic.AtomicInteger
    import java.time.LocalDateTime
    import services.movies.MongoScreeningsRepository

    val db     = specDb
    val sink   = new RecordingScreeningsMetrics
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val repo   = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System),
      feed = ChangeFeedOptions(screeningsMetrics = sink))

    val title  = "__integration-test-coalesce__"
    val year   = Some(1905)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val Burst  = 80
    val Imdb   = "tt0000301"

    val dispatched = new AtomicInteger(0)
    val warmed     = new CountDownLatch(1)
    // MATCHED BY imdbId, NOT BY id. The dispatched record's id is RE-DERIVED from the stitched
    // slots (`stitchRow`), and this burst attaches 80 slots whose wire keys carry their own
    // title part — so the film arrives under a different id than the one it was written under,
    // and an id match silently counts nothing. `imdbId` is the stable handle.
    val handle = repo.watchChanges(
      r => if (r.record.imdbId.contains(Imdb)) { dispatched.incrementAndGet(); warmed.countDown() },
      _ => ())
    handle should not be empty
    try {
      // The film has to EXIST for the apply's `findById` to fan anything out, and the stream
      // has to be established before the burst — established by DELIVERY, not by a nap.
      repo.upsert(title, year, MovieRecord(imdbId = Some(Imdb)))
      awaitStreamLive("a warm-up event, so a low projection count below would mean nothing " +
                      "was arriving rather than that it was being coalesced",
                      warmed.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
        scr.upsertSlot(id, "Warm␟c", ListedShowtimes(Seq(Showtime(LocalDateTime.of(2099, 1, 1, pass % 23 + 1, 0), None)), None))
      }
      dispatched.set(0); sink.reset()

      // THE BURST: one film, 80 different venues, every one a genuine change.
      //
      // THE MINUTE IS RUN-UNIQUE ON PURPOSE. A fixed payload makes this spec pass once and
      // then silently stop testing anything: the second run writes exactly what the first
      // left behind, the no-op guard drops all 80 writes, nothing rings, and the burst that
      // is the whole point never happens. (Observed — it is why this comment exists.)
      val nonce = (System.nanoTime() / 1000000L % 60L).toInt
      (0 until Burst).foreach(i =>
        scr.upsertSlot(id, s"Venue$i␟c", ListedShowtimes(Seq(Showtime(LocalDateTime.of(2099, 2, 1, i % 23 + 1, nonce), None)), None)))

      // SETTLE ON THE BURST ITSELF rather than on a sentinel written after it. Every delivered
      // event either bought an apply or rode one, so the two counters sum to the burst once it
      // has drained — and a cursor whose window leaked (a coalesced event that forgot to
      // release its demand) stalls and never gets there, which is the other half of this test.
      settleUntil(Burst)(dispatched.get() + sink.coalescedCount)
      withClue(s"only ${dispatched.get() + sink.coalescedCount} of $Burst burst events were " +
               s"accounted for; a coalesced event that fails to release its demand window " +
               s"stalls the cursor for good: ") {
        dispatched.get() + sink.coalescedCount should be >= Burst
      }

      // Reported, because the ratio is the whole point and a green test otherwise hides it:
      // measured on a local replica set, 80 slot changes on one film cost 81 re-projections
      // without this change and a handful with it.
      info(s"burst of $Burst slot changes on one film: ${dispatched.get()} re-projection(s), " +
           s"${sink.coalescedCount} event(s) coalesced")

      // THE COALESCED COUNT IS THE ASSERTION, and the raw projection count deliberately is
      // NOT: how many events find an apply already queued depends on how fast the cursor
      // delivers relative to the writes, and pinning that number would pin the machine rather
      // than the behaviour. Events that rode an existing apply are counted exactly, and are
      // zero without this change however the timing falls.
      withClue(s"nothing was coalesced (the burst bought ${dispatched.get()} separate " +
               s"re-projections of one film), so a wide release costs one stitch read and one " +
               s"full projection per venue exactly as it did before: ") {
        sink.coalescedCount should be > 0
      }
      withClue("coalescing must not swallow the change: the burst has to leave at least one " +
               "re-read behind, or the film's move never reaches the read model at all: ") {
        dispatched.get() should be > 0
      }
      // …and no update was lost: the film ends up carrying every venue of the burst.
      scr.findForFilm(id).keySet should contain allElementsOf (0 until Burst).map(i => s"Venue$i␟c")
    } finally {
      handle.foreach(_.close()); scr.deleteFilm(id)
      repo.delete(title, year); repo.close()
    }
  }

  // THE THIRD CURSOR'S BLIND SPOT (2026-09-15). `dropCinemaSlots` writes `retainedSynopses`
  // to `movies` in the SAME tick it deletes the dropped venue's `screenings` row — one
  // logical event, two collections, two cursors, which used to buy the film two
  // re-projections instead of one. `updateIfPresent` is the exact method `MovieCache`'s
  // `dropCinemaSlots`/`putIfPresent` calls, so driving it directly here (below the cache)
  // exercises the same write shape production makes.
  it should "coalesce a movies retainedSynopses write with the screenings delete it causes, onto one re-projection" in {
    import java.util.concurrent.{CountDownLatch, TimeUnit}
    import java.util.concurrent.atomic.AtomicInteger
    import java.time.LocalDateTime
    import services.movies.MongoScreeningsRepository

    val db            = specDb
    val movieSink     = new RecordingMovieChangeMetrics
    val screeningsSink = new RecordingScreeningsMetrics
    val scr           = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val repo          = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System),
      feed = ChangeFeedOptions(changeStreamMetrics = movieSink, screeningsMetrics = screeningsSink))

    val title = "__integration-test-movies-side-coalesce__"
    val year  = Some(1906)
    val id    = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val Imdb  = "tt0000302"
    // The stale-slot prune drops every venue a film lost IN ONE PASS, together — realistically
    // more than one, so this drives `updateIfPresent` the same shape: one `movies` write
    // (`retainedSynopses` for the whole set) plus one `screenings` delete PER dropped venue,
    // all in the one call. `Multikino`/`Helios` stay (the survivors).
    val droppedCinemas: Seq[Source] = Seq(KinoApollo, KinoBulgarska, CharlieMonroe, CinemaCityKinepolis,
      KinoMuza, KinoPalacowe, CinemaCityPoznanPlaza, Rialto, CinemaCityWroclavia, CinemaCityKorona)
    val Dropped = droppedCinemas.size

    val dispatched = new AtomicInteger(0)
    val warmed     = new CountDownLatch(1)
    val handle = repo.watchChanges(
      r => if (r.record.imdbId.contains(Imdb)) { dispatched.incrementAndGet(); warmed.countDown() },
      _ => ())
    handle should not be empty
    try {
      def slotOf(c: Source, hour: Int) = c -> SourceData(title = Some(title), synopsis = Some(s"${c.displayName}'s synopsis"),
        showtimes = Seq(Showtime(LocalDateTime.of(2026, 6, 1, hour, 0), None)))
      val before = MovieRecord(imdbId = Some(Imdb), data =
        (droppedCinemas.zipWithIndex.map { case (c, i) => slotOf(c, i % 23 + 1) } :+ slotOf(Helios, 22)).toMap)
      repo.upsert(title, year, before)
      awaitStreamLive("a warm-up event, so a low dispatch count below would mean nothing was arriving " +
                      "rather than that it was being coalesced",
                      warmed.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
        scr.upsertSlot(id, "Warm␟c", ListedShowtimes(Seq(Showtime(LocalDateTime.of(2099, 1, 1, pass % 23 + 1, 0), None)), None))
      }
      // Drain any trailing warm-up deliveries still in flight: the warm-up loop issues a new
      // write on EVERY pass until the first one's dispatch lands, so several of its writes can
      // still be propagating when the latch fires. Wait for the dispatch count to stop moving
      // before resetting, or a late warm-up delivery is miscounted as part of the real event.
      var lastSeen    = dispatched.get()
      var quietPasses = 0
      while (quietPasses < 5) {
        Thread.sleep(100)
        val now = dispatched.get()
        if (now == lastSeen) quietPasses += 1 else { quietPasses = 0; lastSeen = now }
      }
      dispatched.set(0); movieSink.reset(); screeningsSink.reset()

      // No `slots` repository is wired here (this spec's screenings-only setup, matching the
      // burst test above), so the `movies` patch also carries every dropped venue's
      // `sourceData` removal alongside `retainedSynopses` — still ONE movies-doc write.
      val after = before.copy(
        data             = before.data -- droppedCinemas,
        retainedSynopses = droppedCinemas.map(c => c -> s"${c.displayName}'s synopsis").toMap)
      repo.updateIfPresent(title, year, before, after) shouldBe true

      // SETTLE ON THE EVENTS THEMSELVES, exactly as the burst test above does: one movies
      // event plus one screenings delete per dropped venue is `1 + Dropped` raw events, each
      // either bought its own apply or rode one.
      //
      // `updateIfPresent`'s 10 screenings deletes are issued ONE AT A TIME on the calling
      // thread, each waiting on its own round trip before the next fires — so each one's change
      // event typically arrives after the PRIOR one's apply already finished and removed the
      // film from `sideApplyPending`, buying this test little to no cross-event coalescing. Up
      // to 11 genuinely separate blocking stitch-reads, serialized through the one shared apply
      // thread, is the expected shape here, not a bug.
      //
      // Flaked at 60s TWICE (Main CI 2026-09-16 and 2026-09-18: "only 1 of 11 event(s) were
      // accounted for"), reproduced 0 times locally at any budget both times, which looked like
      // a demand-window bug and got the settle budget widened twice chasing it (20s -> 60s ->
      // 150s). The real cause (630eba965, 2026-09-19): two SIBLING tests just above ("resume the
      // change stream"/"resume the screenings change stream") ran their persistent-`resumeTokens`
      // cursors against the SAME SHARED `kinowo` database this test also uses, watching
      // the WHOLE `movies`/`screenings` collections with no server-side schema filter. Under
      // `IntegrationTest / parallelExecution := true` (many spec CLASSES run concurrently), ANY
      // sibling spec's write to those shared collections rang those two cursors too, and a shape
      // they didn't expect broke their decode — which then degraded the shared local `mongod`
      // (repeated reopen/backoff cycles) enough to produce the `RatingCadenceStore`/`UptimeSync`
      // `IllegalStateException: state should be: open` and `MongoStagingFolder` `WriteConflict`s
      // seen in the SAME runs, none of which share a line of code with any of these three tests.
      // FIXED: the two sibling resume tests now run against their own `IsolatedMongoDatabase`
      // (matching the "drop invalidates a persisted token" test below, which was isolated the
      // same way earlier for the same reason) — see the [[ChangeStreamDemand]] doc and
      // `ChangeStreamDemandSpec`/`MovieChangeStreamSpec` for confirmation the demand-window
      // release bookkeeping itself was never the bug. With the real cause fixed, this path
      // settles in ~2s (630eba965's own verification run: "2 re-projection(s)... 11 of 11
      // accounted for"), so the budget is back down to 20s — real headroom over that, not 150s
      // of slack for a genuine regression to hide behind.
      val TotalEvents = 1 + Dropped
      settleUntil(TotalEvents)(dispatched.get() + movieSink.coalescedCount + screeningsSink.coalescedCount)
      val accounted = dispatched.get() + movieSink.coalescedCount + screeningsSink.coalescedCount
      info(s"1 movies write + $Dropped screenings deletes (one logical slot-drop pass): " +
           s"${dispatched.get()} re-projection(s), ${movieSink.coalescedCount} movies-cursor + " +
           s"${screeningsSink.coalescedCount} screenings-cursor event(s) coalesced")
      withClue(s"only $accounted of $TotalEvents event(s) were accounted for; a coalesced event " +
               s"that fails to release its demand window stalls the cursor for good: ") {
        accounted should be >= TotalEvents
      }
      withClue(s"nothing coalesced ACROSS cursors (the drop bought ${dispatched.get()} separate " +
               s"re-projections of one film), so a slot-drop still costs one full re-projection per " +
               s"collection it touched: ") {
        (movieSink.coalescedCount + screeningsSink.coalescedCount) should be > 0
      }
      // …and no update was lost: every dropped venue is gone, the survivor remains.
      scr.findForFilm(id).keySet.intersect(droppedCinemas.map(_.displayName).toSet) shouldBe empty
      scr.findForFilm(id).keySet should contain(Helios.displayName)
    } finally {
      handle.foreach(_.close()); scr.deleteFilm(id)
      repo.delete(title, year); repo.close()
    }
  }

  it should "not ring the screenings stream for a write that changes nothing" in {
    import java.util.concurrent.atomic.AtomicInteger
    import java.util.concurrent.{CountDownLatch, TimeUnit}
    import java.time.LocalDateTime
    import services.movies.{MongoScreeningsRepository, ScreeningsMetrics}

    val sink = new RecordingScreeningsMetrics
    val db       = specDb
    val repo     = new MongoScreeningsRepository(Some(db), metrics = sink, clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val film     = "__it-screenings-noop__"
    val after    = "__it-screenings-noop-tripwire__"
    val drain    = "__it-screenings-noop-drain__"
    val slot     = "Multikino␟M"
    def at(h: Int) = Seq(Showtime(LocalDateTime.of(2099, 1, 1, h, 0), None))

    val rings    = new AtomicInteger(0)
    val warmed   = new CountDownLatch(1)
    val tripwire = new CountDownLatch(1)
    val drained  = new CountDownLatch(1)
    // Both latches and the counter are fed from ONE watcher, so they see one cursor's
    // ordering. Nothing here reads Mongo — the callback runs on the driver's event loop.
    val handle   = repo.watchApplied { (fid, applied) =>
      if (fid == film)  { rings.incrementAndGet(); warmed.countDown() }
      if (fid == after) tripwire.countDown()
      if (fid == drain) drained.countDown()
      applied()
    }
    handle should not be empty
    try {
      // Establish by DELIVERY, not by napping: write a fresh hour each pass until one comes
      // back. Every pass is a genuine change, so each has an event owed.
      awaitStreamLive("a warm-up event", warmed.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { hour =>
        repo.upsertSlot(film, slot, ListedShowtimes(at(hour % 23 + 1), None))
      }

      // A warm-up pass whose event was slow can have been followed by another pass, whose event is
      // still in flight: counting from here would charge it to the no-op writes. One cursor
      // delivers in order, so once a later write's event is back every warm-up event is too.
      repo.upsertSlot(drain, slot, ListedShowtimes(at(6), None))
      withClue("the drain write never arrived: ")(drained.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true)

      val settled = repo.findForFilm(film)(slot)
      rings.set(0); sink.reset()

      // (1) THE REDUNDANT WRITES — byte-identical to what is stored, through BOTH write paths.
      repo.upsertSlot(film, slot, ListedShowtimes(settled, None))
      repo.replaceFilm(film, Map(slot -> ListedShowtimes(settled, None)))
      // (2) THE TRIPWIRE — a different film, so a genuine change whose event orders after
      //     anything (1) could have produced.
      repo.upsertSlot(after, slot, ListedShowtimes(at(7), None))

      withClue("the tripwire write never arrived, so the stream stopped rather than stayed quiet: ") {
        tripwire.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      }
      withClue("two byte-identical writes rang the screenings stream, and every ring costs " +
               "the read-model projector a stitch read plus a full projection of the film: ") {
        rings.get() shouldBe 0
      }
      withClue("the redundant rows must be COUNTED as dropped, not silently skipped — that " +
               "count is the canary this class of problem is diagnosed from: ") {
        sink.wrote(ScreeningsMetrics.Outcome.Unchanged) shouldBe 2 // upsertSlot's row, and replaceFilm's
        sink.wrote(ScreeningsMetrics.Outcome.Written)   shouldBe 1 // only the tripwire
      }
    } finally {
      handle.foreach(_.close()); repo.deleteFilm(film); repo.deleteFilm(after); repo.deleteFilm(drain)
      repo.close()
    }
  }

  it should "handle Enrichments with all-None optional fields" in {
    val title = "__integration-test-sparse__"
    val toStore = MovieRecord(
      imdbId         = Some("tt0000002")
    )
    repository.upsert(title, None, toStore)
    val found = repository.findAll().find(r => r.record.imdbId.contains("tt0000002"))
    found should not be empty
    val e = found.get.record
    e.imdbId         shouldBe Some("tt0000002")
    e.imdbRating     shouldBe None
    e.metascore      shouldBe None
    e.originalTitle  shouldBe None
    e.filmwebUrl     shouldBe None
    e.filmwebRating  shouldBe None
    e.rottenTomatoes    shouldBe None
    e.metacriticUrl     shouldBe None
    e.rottenTomatoesUrl shouldBe None
  }

  // Cinema slots are persisted under sourceData.<cinemaName>. Round-trip
  // every Option field plus a co-production country list to confirm decode
  // matches encode for the per-cinema sub-document.
  it should "round-trip a SourceData slot including the production countries" in {
    val title = "__integration-test-sourcedata-country__"
    val year  = Some(2026)
    val slot  = SourceData(
      title          = Some(title),
      originalTitle  = Some("Original"),
      synopsis       = Some("synopsis"),
      cast           = Seq("cast list"),
      director       = Seq("dir"),
      runtimeMinutes = Some(123),
      releaseYear    = Some(2025),
      countries      = Seq("Polska", "Francja"),
      posterUrl      = Some("https://example/poster.jpg"),
      filmUrl        = Some("https://example/film"),
      showtimes      = Seq.empty
    )
    val toStore = MovieRecord(
      imdbId = Some("tt0000003"),
      data   = Map[Source, SourceData](Helios -> slot)
    )
    repository.upsert(title, year, toStore)

    val found = repository.findAll().find(r => r.title == title && r.year == year)
    found should not be empty
    val e = found.get.record
    e.cinemaData.keySet shouldBe Set(Helios)
    e.cinemaData(Helios).countries shouldBe Seq("Polska", "Francja")
    e.cinemaData(Helios).filmUrl shouldBe Some("https://example/film")
    // Merged accessor surfaces the only cinema's countries.
    e.countries shouldBe Seq("Polska", "Francja")
  }

  // Regression: a cinema whose displayName contains a dot ("Helios Ostrów Wlkp.")
  // can't be written via the per-source `$set sourceData.<name>` diff path —
  // MongoDB reads the dot as a nesting separator and rejects the update (code 56,
  // "empty field name"). updateIfPresent must fall back to a full-document replace
  // so the slot still persists. Fails before the fix (the $set is rejected →
  // updateIfPresent returns false and nothing is written).
  it should "persist a per-source slot whose cinema displayName contains a dot" in {
    val title  = "__integration-test-dotted-cinema__"
    val year   = Some(1902)
    val before = MovieRecord(
      imdbId = Some("tt0000004"),
      data   = Map[Source, SourceData](Multikino -> SourceData(title = Some("Dotted"))))
    repository.upsert(title, year, before) // create the row
    val after = before.copy(data = before.data +
      (HeliosOstrowWlkp -> SourceData(title = Some("Dotted"), synopsis = Some("from Ostrów"))))

    repository.updateIfPresent(title, year, before, after) shouldBe true

    val found = repository.findAll().find(r => r.record.imdbId.contains("tt0000004"))
    found should not be empty
    found.get.record.cinemaData.get(HeliosOstrowWlkp).flatMap(_.synopsis) shouldBe Some("from Ostrów")
  }

  // Regression: the dotted-name fallback above does a WHOLE-document replace. Writing the
  // in-memory cache row verbatim NULLS any Mongo-owned field the cache lacks — a rating not
  // yet rehydrated after a restart, or an out-of-band FilmwebUrlAudit edit — on EVERY scrape
  // tick for EVERY dotted-name cinema (common in Poland: "Helios Ostrów Wlkp."). The fallback
  // must apply the field-level diff to the PERSISTED doc, so an unrelated slot change leaves
  // the rating intact. Fails before the fix (the replace nulls imdbRating); passes after.
  it should "preserve a Mongo-owned rating when a dotted-name slot changes (no full-replace null)" in {
    val title  = "__integration-test-dotted-rating__"
    val year   = Some(1904)
    val stored = MovieRecord(
      imdbId = Some("tt0000006"), imdbRating = Some(7.5), metascore = Some(80),
      data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Dotted"))))
    repository.upsert(title, year, stored) // Mongo holds the rating

    // The scrape tick's cache row lost the rating (evicted, not yet rehydrated) and adds a
    // dotted-name slot — the exact case that drives the full-replace fallback.
    val before = stored.copy(imdbRating = None, metascore = None)
    val after  = before.copy(data = before.data +
      (HeliosOstrowWlkp -> SourceData(title = Some("Dotted"), synopsis = Some("from Ostrów"))))
    repository.updateIfPresent(title, year, before, after) shouldBe true

    val found = repository.findAll().find(r => r.record.imdbId.contains("tt0000006"))
    found should not be empty
    val e = found.get.record
    e.imdbRating shouldBe Some(7.5) // survived the dotted-name full replace…
    e.metascore  shouldBe Some(80)
    e.cinemaData.get(HeliosOstrowWlkp).flatMap(_.synopsis) shouldBe Some("from Ostrów") // …and the slot change landed
  }

  // THE LOST UPDATE in that same fallback: it read the document, patched it, and replaced it on `_id`
  // alone — so a rating refresh landing between the read and the replace was wiped by it. The replace
  // now lands only over the document as read, and patches again what it finds on a mismatch.
  it should "keep a rating written between the dotted-name fallback's read and its replace" in {
    val title  = "__integration-test-dotted-race__"
    val year   = Some(1906)
    val stored = MovieRecord(imdbId = Some("tt0000007"), imdbRating = Some(6.0),
      data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Race"))))
    var raced = false
    val racing: MongoMovieRepository = MongoMovies.watched(
      MovieStoreSources(
        Some(specDb),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System),
      tuning = MovieStoreTuning(
        dottedReplaceRead = real => (c, id) => {
          val asRead = real(c, id)
          if (!raced) {
            raced = true
            repository.updateIfPresent(title, year, stored, stored.copy(imdbRating = Some(8.8))) shouldBe true
          }
          asRead
        }))
    repository.upsert(title, year, stored)
    val after = stored.copy(data = stored.data + (HeliosOstrowWlkp -> SourceData(title = Some("Race"), synopsis = Some("from Ostrów"))))
    racing.updateIfPresent(title, year, stored, after) shouldBe true

    val e = repository.findAll().find(_.record.imdbId.contains("tt0000007")).getOrElse(fail("film gone")).record
    e.imdbRating shouldBe Some(8.8) // the refresh that landed in between survived…
    e.cinemaData.get(HeliosOstrowWlkp).flatMap(_.synopsis) shouldBe Some("from Ostrów") // …and the slot change landed over it
  }

  // THE SAME RACE INSIDE ONE MILLISECOND. The guard compared `updatedAt` alone, stamped from a bare
  // clock reading: a refresh landing in the millisecond of the read carried the stamp read, so the
  // replace took the refreshed row for the one it had read and wiped the rating. The clock here
  // never moves, so every write shares one millisecond.
  it should "keep a rating written in the same millisecond as the dotted-name fallback's read" in {
    val title  = "__integration-test-dotted-same-ms__"
    val year   = Some(1907)
    val stored = MovieRecord(imdbId = Some("tt0000008"), imdbRating = Some(6.0),
      data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Same ms"))))
    var raced  = false
    lazy val repo: MongoMovieRepository =
      MongoMovies.watched(
        MovieStoreSources(
          Some(specDb),
          new tools.MutableClock(java.time.Instant.parse("2026-09-07T12:00:00Z")),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System),
        tuning = MovieStoreTuning(
          dottedReplaceRead = real => (c, id) => {
            val asRead = real(c, id)
              if (!raced) { raced = true; repo.updateIfPresent(title, year, stored, stored.copy(imdbRating = Some(8.8))) shouldBe true }
              asRead
            }))
    try {
      repo.upsert(title, year, stored)
      val after = stored.copy(data = stored.data + (HeliosOstrowWlkp -> SourceData(title = Some("Same ms"), synopsis = Some("from Ostrów"))))
      repo.updateIfPresent(title, year, stored, after) shouldBe true

      val e = repository.findAll().find(_.record.imdbId.contains("tt0000008")).getOrElse(fail("film gone")).record
      e.imdbRating shouldBe Some(8.8)
      e.cinemaData.get(HeliosOstrowWlkp).flatMap(_.synopsis) shouldBe Some("from Ostrów")
    } finally repo.close()
  }

  // …AND ACROSS PROCESSES, where no one sequence orders the stamps: another writer (a second worker
  // mid-rollout, a script) can stamp exactly the instant read. The racing write here is made to — its
  // clock starts a millisecond before that stamp — and the replace must still see the row moved.
  it should "keep a rating another process wrote with the very stamp the dotted-name fallback read" in {
    val title  = "__integration-test-dotted-equal-stamp__"
    val year   = Some(1908)
    val stored = MovieRecord(imdbId = Some("tt0000009"), imdbRating = Some(6.0),
      data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Equal stamp"))))
    var collided: Option[(java.time.Instant, java.time.Instant)] = None
    val repo: MongoMovieRepository =
      MongoMovies.watched(
        MovieStoreSources(
          Some(specDb),
          new tools.MutableClock(java.time.Instant.parse("2026-09-07T12:00:00Z")),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System),
        tuning = MovieStoreTuning(
          dottedReplaceRead = real => (c, id) => {
            val asRead = real(c, id)
              if (collided.isEmpty) {
                val readStamp = java.time.Instant.ofEpochMilli(asRead.getOrElse(fail("row absent")).whole.getDateTime("updatedAt").getValue)
                val other = MongoMovies.watched(MovieStoreSources(Some(specDb), new tools.MutableClock(readStamp.minusMillis(1)),
                  normalizer = titleNormalizer, stopwatch = _root_.tools.Stopwatch.System))
                try {
                  other.updateIfPresent(title, year, stored, stored.copy(imdbRating = Some(8.8))) shouldBe true
                  val written = Option(Await.result(c.find(Filters.eq("_id", id)).first().toFuture(), SpecTimeouts.Io)).getOrElse(fail("row gone")).updatedAt
                  collided = Some(readStamp -> written)
                } finally other.close()
              }
              asRead
            }))
    try {
      repo.upsert(title, year, stored)
      val after = stored.copy(data = stored.data + (HeliosOstrowWlkp -> SourceData(title = Some("Equal stamp"), synopsis = Some("from Ostrów"))))
      repo.updateIfPresent(title, year, stored, after) shouldBe true

      withClue("the racing write must carry the stamp read, or this proves nothing: ")(collided.exists { case (r, w) => r == w } shouldBe true)
      val e = repository.findAll().find(_.record.imdbId.contains("tt0000009")).getOrElse(fail("film gone")).record
      e.imdbRating shouldBe Some(8.8)
      e.cinemaData.get(HeliosOstrowWlkp).flatMap(_.synopsis) shouldBe Some("from Ostrów")
    } finally repo.close()
  }

  // A row that moves under EVERY attempt: the fallback gives up after its attempts rather than
  // replacing blind, and reports the write as not landed (false), so the cache rolls its copy back
  // and the next tick retries — the last racing write stays, the patch is not half-applied.
  it should "report a dotted-name write that the row kept changing under as not landed, replacing nothing" in {
    val title  = "__integration-test-dotted-always-raced__"
    val year   = Some(1950)
    val stored = MovieRecord(imdbId = Some("tt0000150"), imdbRating = Some(6.0),
      data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Always raced"))))
    var races  = 0
    val racing: MongoMovieRepository = MongoMovies.watched(
      MovieStoreSources(
        Some(specDb),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System),
      tuning = MovieStoreTuning(
        dottedReplaceRead = real => (c, id) => {
          val asRead = real(c, id)
          races += 1
          repository.updateIfPresent(title, year, stored, stored.copy(imdbRating = Some(7.0 + races))) shouldBe true
          asRead
        }))
    try {
      repository.upsert(title, year, stored)
      val after = stored.copy(data = stored.data + (HeliosOstrowWlkp -> SourceData(title = Some("Always raced"), synopsis = Some("from Ostrów"))))
      racing.updateIfPresent(title, year, stored, after) shouldBe false

      races shouldBe services.movies.MovieRepository.DottedReplaceAttempts
      val e = repository.findAll().find(_.record.imdbId.contains("tt0000150")).getOrElse(fail("film gone")).record
      e.imdbRating shouldBe Some(7.0 + races)            // the last racing write stands…
      e.cinemaData.get(HeliosOstrowWlkp) shouldBe None   // …and the patch never landed over it
    } finally racing.close()
  }

  // An ABSENT row on the dotted-name path: there is nothing to patch, so nothing is written — no
  // replace, no insert, and no side-collection delta for a film that is not stored.
  it should "report a dotted-name write to an absent row as not present, writing nothing" in {
    val title  = "__integration-test-dotted-absent__"
    val year   = Some(1951)
    val before = MovieRecord(imdbId = Some("tt0000151"), data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Absent"))))
    val after  = before.copy(data = before.data + (HeliosOstrowWlkp -> SourceData(title = Some("Absent"), synopsis = Some("from Ostrów"))))

    repository.updateIfPresent(title, year, before, after) shouldBe false
    repository.findAll().find(_.record.imdbId.contains("tt0000151")) shouldBe None
  }

  // The split is on whenever a screenings repo is wired: `movies` is written WITHOUT
  // showtimes, reads stitch them from `screenings`, a showtimes-only change leaves
  // `movies` untouched, and a `screenings` change fans out a stitched upsert (so the
  // projector re-projects). Verified against a real replica set.
  it should "split reads: strip showtimes from movies, stitch from screenings, and fan out screenings changes" in {
    import services.movies.MongoScreeningsRepository
    import java.util.concurrent.{CountDownLatch, TimeUnit}
    // ITS OWN DATABASE: this test's change stream watches the whole `screenings` collection,
    // and in the shared one every sibling spec's write is decoded by it (see the poison below).
    tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "split-reads-spec") { db =>
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val repo   = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val plain  = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System)) // no stitch → sees the raw movies doc
    try {
      val title = "__integration-test-splitreads__"
      val year  = Some(1905)
      val id    = StoredMovieRecord.keyFor(title, year, titleNormalizer)
      val key   = Multikino.displayName
      val slot  = SourceData(title = Some("SR"),
        showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 1, 18, 0), Some("https://book/sr-1"))))
      val base  = MovieRecord(imdbId = Some("tt0000014"), data = Map[Source, SourceData](Multikino -> slot))

      repo.upsert(title, year, base)
      scr.findForFilm(id).get(key).map(_.size) shouldBe Some(1)                                   // showtimes in screenings
      plain.findById(FilmId(id)).flatMap(_.record.cinemaData.get(Multikino)).map(_.showtimes.size) shouldBe Some(0) // …stripped from movies
      repo.findById(FilmId(id)).flatMap(_.record.cinemaData.get(Multikino)).map(_.showtimes.size) shouldBe Some(1)  // …stitched back on read

      // showtimes-only change → screenings grows, movies stays put, read reflects it
      val after = base.copy(data = Map[Source, SourceData](Multikino ->
        slot.copy(showtimes = slot.showtimes :+ Showtime(java.time.LocalDateTime.of(2026, 6, 1, 21, 0), Some("https://book/sr-2")))))
      repo.updateIfPresent(title, year, base, after) shouldBe true
      scr.findForFilm(id).get(key).map(_.size) shouldBe Some(2)
      repo.findById(FilmId(id)).flatMap(_.record.cinemaData.get(Multikino)).map(_.showtimes.size) shouldBe Some(2)

      // foreachRecord (the read-model RECONCILE + showtime metrics) must ALSO stitch —
      // else the reconcile projects empty showtimes and prunes web_screenings for every
      // film not re-scraped since boot (the 2026-07-02 served-films drop).
      var seen = 0
      repo.foreachRecord(r => if (r.id.value == id)
        seen = r.record.cinemaData.get(Multikino).map(_.showtimes.size).getOrElse(0)) shouldBe tools.ScanOutcome.Complete
      seen shouldBe 2

      // a screenings change fans out a (stitched) upsert on the movies change stream
      //
      // The bell is RE-ARMED rather than a single latch, because the warm-up below has to
      // ring it too — the callback filters on this film's id, and warming a different film
      // would leave the id this test actually asserts on unproven. Ring it with a throwaway
      // cinema key, so the `Multikino` slot chain the assertions above and below run on is
      // untouched, then fit a fresh latch for the write that matters.
      val bell   = new java.util.concurrent.atomic.AtomicReference(new CountDownLatch(1))
      val handle = repo.watchChanges(
        r => if (r.id.value == id) bell.get().countDown(), _ => ())
      try {
        awaitStreamLive("a warm-up fanout for the split-reads film",
                        bell.get().await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
          scr.upsertSlot(id, "Warm␟c",
            ListedShowtimes(Seq(Showtime(java.time.LocalDateTime.of(2099, 1, 1, pass % 23 + 1, 0), None)), None))
        }
        bell.set(new CountDownLatch(1))
        // The shape that flaked this test under the parallel itAll, when it shared a database: a
        // `screenings` row with no `filmId`. Decoded inside the driver, it ENDED the cursor
        // ("Missing field: filmId") and the fanout below never came; it is one skipped event now.
        Await.result(db.getCollection[Document]("screenings")
          .insertOne(Document("_id" -> "__integration-test-sibling-poison__")).toFuture(), SpecTimeouts.Io)
        val after2 = after.copy(data = Map[Source, SourceData](Multikino ->
          after.data(Multikino).copy(showtimes = after.data(Multikino).showtimes :+
            Showtime(java.time.LocalDateTime.of(2026, 6, 1, 22, 0), Some("https://book/sr-3")))))
        repo.updateIfPresent(title, year, after, after2) // showtimes-only → screenings write → fanout
        bell.get().await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      } finally handle.foreach(_.close())

      repo.delete(title, year)
      scr.findForFilm(id) shouldBe empty
    } finally plain.close()
    }
  }

  // Dual write into `movie_slots`: wiring a SlotsRepository mirrors each film's slots
  // into their own rows WITHOUT changing what `movies` stores or what reads return.
  // That reversibility is the whole point of this phase — the read flip comes later,
  // and only after a backfill. Verified against a real replica set.
  it should "dual-write cinema slots into movie_slots while movies stays the read authority" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val repo   = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    try {
      val title = "__integration-test-slotsplit__"
      val year  = Some(1907)
      val id    = StoredMovieRecord.keyFor(title, year, titleNormalizer)
      val key   = Multikino.displayName
      val slot  = SourceData(title = Some("SS"), posterUrl = Some("https://poster/ss.png"),
        showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 1, 18, 0), Some("https://book/ss-1"))))
      val base  = MovieRecord(imdbId = Some("tt0000015"), data = Map[Source, SourceData](Multikino -> slot))

      repo.upsert(title, year, base)
      // mirrored into movie_slots, with showtimes left to `screenings`
      slots.findForFilm(id).get(key).flatMap(_.posterUrl) shouldBe Some("https://poster/ss.png")
      slots.findForFilm(id)(key).showtimes                shouldBe empty
      // …and `movies` is still the read authority: the record reads back unchanged
      repo.findById(FilmId(id)).flatMap(_.record.cinemaData.get(Multikino)).flatMap(_.posterUrl) shouldBe
        Some("https://poster/ss.png")

      // a metadata change mirrors through updateIfPresent
      val after = base.copy(data = Map[Source, SourceData](Multikino -> slot.copy(posterUrl = Some("https://poster/ss2.png"))))
      repo.updateIfPresent(title, year, base, after) shouldBe true
      slots.findForFilm(id).get(key).flatMap(_.posterUrl) shouldBe Some("https://poster/ss2.png")

      // a showtimes-only change must NOT rewrite the slot — that is screenings' job,
      // and the two side collections have to stay independent
      val after2 = after.copy(data = Map[Source, SourceData](Multikino ->
        after.data(Multikino).copy(showtimes = slot.showtimes :+
          Showtime(java.time.LocalDateTime.of(2026, 6, 1, 21, 0), Some("https://book/ss-2")))))
      repo.updateIfPresent(title, year, after, after2) shouldBe true
      scr.findForFilm(id).get(key).map(_.size)           shouldBe Some(2)
      slots.findForFilm(id).get(key).flatMap(_.posterUrl) shouldBe Some("https://poster/ss2.png")
      slots.findForFilm(id)(key).showtimes                shouldBe empty

      // a slot that leaves the film is pruned by the whole-record write
      repo.upsert(title, year, base.copy(data = Map.empty[Source, SourceData]))
      slots.findForFilm(id) shouldBe empty

      // deleting the film clears its slots
      repo.upsert(title, year, base)
      slots.findForFilm(id)  should not be empty
      repo.delete(title, year)
      slots.findForFilm(id) shouldBe empty
    } finally { slots.deleteFilm(StoredMovieRecord.keyFor("__integration-test-slotsplit__", Some(1907), titleNormalizer)) }
  }

  // Read flip: `movie_slots` wins when the film has rows there, and the embedded
  // `movies.sourceData` still serves films the lazy migration has not reached. Both
  // halves matter — the first is the point of the split, the second is what stops it
  // blanking every film that has not been rewritten yet.
  it should "read slots from movie_slots when present and fall back to the embedded map when not" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val split  = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val legacy = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System)) // writes the embedded map only
    val title  = "__integration-test-slotread__"
    val year   = Some(1908)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    try {
      // Carries a showtime so `screenings` is non-empty: scanStitched treats an empty
      // screenings load as a FAILED scan (prune-safety), which would otherwise stop
      // step (3) below from ever seeing a batch.
      val slot = SourceData(title = Some("SR"), posterUrl = Some("https://poster/embedded.png"),
        showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 2, 19, 0), Some("https://book/sr-1"))))
      val base = MovieRecord(imdbId = Some("tt0000016"), data = Map[Source, SourceData](Multikino -> slot))

      // (1) written by a repository with NO slots repo — nothing in movie_slots
      legacy.upsert(title, year, base)
      slots.findForFilm(id) shouldBe empty
      // …the split-aware reader still sees the film, from the embedded map
      split.findById(FilmId(id)).flatMap(_.record.cinemaData.get(Multikino)).flatMap(_.posterUrl) shouldBe
        Some("https://poster/embedded.png")

      // (2) now write through the split repo — movie_slots gains the row and wins the read
      val moved = base.copy(data = Map[Source, SourceData](Multikino -> slot.copy(posterUrl = Some("https://poster/split.png"))))
      split.upsert(title, year, moved)
      slots.findForFilm(id) should not be empty
      split.findById(FilmId(id)).flatMap(_.record.cinemaData.get(Multikino)).flatMap(_.posterUrl) shouldBe
        Some("https://poster/split.png")

      // (3) the corpus scan agrees with the per-film read — the divergence that once
      // dropped 129 films is exactly what a second stitch site can reintroduce
      var scanned: Option[String] = None
      split.foreachRecord(r => if (r.id.value == id)
        scanned = r.record.cinemaData.get(Multikino).flatMap(_.posterUrl)) shouldBe tools.ScanOutcome.Complete
      scanned shouldBe Some("https://poster/split.png")
    } finally { split.delete(title, year); slots.deleteFilm(id) }
  }

  // The DISPLAY TITLE has to survive the slot split too. `StoredMovieDto.toDomain`
  // derives it from the document's own `sourceData` — which the split leaves EMPTY —
  // so every read fell back to the sanitized `_id` prefix ("Integrationtestslottitledrno")
  // and the stitch that repairs the record never re-derived the name. The cache then
  // hydrated the whole corpus under mangled keys and the settle 16 minutes later
  // "re-spelled" each one back, rewriting 1240 of 1603 UK rows per boot under
  // byte-identical `_id`s (prod, 2026-07-28 06:29Z). The title must come from the
  // STITCHED record, not the hollow document.
  it should "derive the display title from the stitched slots, not the sanitized _id prefix" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val split  = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    // Spaces and a dot, so `sanitize` (which strips both) cannot round-trip the title —
    // exactly the shape 78% of the corpus has, and the reason single-word films
    // ("Interstellar") were the only ones the settle left alone.
    val title  = "Integration Test Slottitle Dr. No"
    val year   = Some(1909)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    try {
      val slot = SourceData(title = Some(title), posterUrl = Some("https://poster/st.png"),
        showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 3, 19, 0), Some("https://book/st-1"))))
      split.upsert(title, year, MovieRecord(imdbId = Some("tt0000024"),
        data = Map[Source, SourceData](Multikino -> slot)))
      // the slots really did move out of `movies`, so this is the split's read path
      slots.findForFilm(id) should not be empty

      split.findById(FilmId(id)).map(_.title)                              shouldBe Some(title)
      split.findAll().find(r => r.id.value == id).map(_.title) shouldBe Some(title)
      var scanned: Option[String] = None
      split.foreachRecord(r => if (r.id.value == id) scanned = Some(r.title)) shouldBe tools.ScanOutcome.Complete
      scanned shouldBe Some(title)
    } finally { split.delete(title, year); slots.deleteFilm(id) }
  }

  // The payoff: once the slots have landed, `movies` stops carrying sourceData at all,
  // so the document the change stream re-decodes on every write is a fraction of its
  // former size. Guarded by the rule that the embedded copy is only dropped after the
  // slot write is CONFIRMED — the one way this migration could lose a film.
  it should "drop the embedded sourceData once the slots have landed, and keep it when they have not" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    import models.SourceData
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val title  = "__integration-test-slotretire__"
    val year   = Some(1909)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    // Sees the RAW movies doc — no stitching — so it can prove what is actually stored.
    val raw    = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    try {
      val slot = SourceData(title = Some("SR"), posterUrl = Some("https://poster/retire.png"),
        showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 3, 19, 0), Some("https://book/rt-1"))))
      val base = MovieRecord(imdbId = Some("tt0000017"), data = Map[Source, SourceData](Multikino -> slot))

      // slots land → movies carries NO sourceData, and the film still reads complete
      val split = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(scr),
          slots = Some(slots),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      split.upsert(title, year, base)
      raw.findById(FilmId(id)).map(_.record.data.size)                                         shouldBe Some(0)
      slots.findForFilm(id)                                                            should not be empty
      split.findById(FilmId(id)).flatMap(_.record.cinemaData.get(Multikino)).flatMap(_.posterUrl) shouldBe
        Some("https://poster/retire.png")

      // a slots store that FAILS to write must leave the embedded copy in place, or the
      // film would have no cinemas in either collection
      val degraded = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(scr),
          slots = Some(new services.movies.UnwritableSlotsRepository),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      degraded.upsert(title, year, base)
      raw.findById(FilmId(id)).map(_.record.data.size) shouldBe Some(1)   // embedded copy retained
    } finally { raw.delete(title, year); slots.deleteFilm(id) }
  }

  // A patch must not put the slots back. `upsert` drops the embedded map once the slots
  // land; if `updateIfPresent` still wrote `sourceData.<slot>`, the very next metadata
  // change would rebuild it field by field and the document would creep back to full size.
  it should "not resurrect the embedded sourceData through a later patch" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    import models.SourceData
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val split  = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val raw    = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))   // sees the stored doc, unstitched
    val title  = "__integration-test-slotpatch__"
    val year   = Some(1910)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    try {
      val slot = SourceData(title = Some("SP"), posterUrl = Some("https://poster/p1.png"),
        showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 4, 19, 0), Some("https://book/sp-1"))))
      val base = MovieRecord(imdbId = Some("tt0000018"), data = Map[Source, SourceData](Multikino -> slot))

      split.upsert(title, year, base)
      raw.findById(FilmId(id)).map(_.record.data.size) shouldBe Some(0)   // stripped by the upsert

      // a metadata-only patch: slots move, `movies` stays empty
      val after = base.copy(data = Map[Source, SourceData](Multikino -> slot.copy(posterUrl = Some("https://poster/p2.png"))))
      split.updateIfPresent(title, year, base, after) shouldBe true
      raw.findById(FilmId(id)).map(_.record.data.size) shouldBe Some(0)   // still no embedded copy
      slots.findForFilm(id).get(Multikino.displayName).flatMap(_.posterUrl) shouldBe Some("https://poster/p2.png")
      // …and the film still reads complete through the split-aware repository
      split.findById(FilmId(id)).flatMap(_.record.cinemaData.get(Multikino)).flatMap(_.posterUrl) shouldBe
        Some("https://poster/p2.png")
    } finally { raw.delete(title, year); slots.deleteFilm(id) }
  }

  // Once slots moved out, a metadata-only change writes nothing but `movie_slots` — and the
  // read model must still hear about it, or it silently stops updating for every title/
  // poster/synopsis edit. The `movie_slots` cursor carries it now; the write used to touch
  // `movies` instead, as a stand-in for the watcher that collection did not have, and the
  // two together fanned one logical change out twice. This pins BOTH halves: the change
  // arrives, and it arrives exactly once.
  it should "still fan out a change event when only the slots changed" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    import java.util.concurrent.{CountDownLatch, TimeUnit}
    import models.SourceData
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val split  = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val title  = "__integration-test-slotfanout__"
    val year   = Some(1911)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    // Declared out here, not beside the watcher: the `finally` below cleans them up.
    val warmTitle = "__integration-test-slotfanout-warm__"
    val warmId    = StoredMovieRecord.keyFor(warmTitle, year, titleNormalizer)
    try {
      val slot = SourceData(title = Some("SF"), posterUrl = Some("https://poster/f1.png"),
        showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 5, 19, 0), Some("https://book/sf-1"))))
      val base = MovieRecord(imdbId = Some("tt0000019"), data = Map[Source, SourceData](Multikino -> slot))
      split.upsert(title, year, base)

      val fanouts = new java.util.concurrent.atomic.AtomicInteger(0)
      val got     = new CountDownLatch(1)
      val handle  = split.watchChanges(r => if (r.id.value == id) { fanouts.incrementAndGet(); got.countDown() }, _ => ())
      try {
        // Warm on a SEPARATE film, because `fanouts` must count only this film's own
        // change -- counting exactly one is the whole assertion below. And warm the
        // `movie_slots` cursor, the one the change below rides: a warm-up that only
        // reached `movies` left this write racing its cursor's open (a Main CI flake).
        awaitCursorLive(split, ChangeStreamLiveness.Slots) { pass =>
          split.upsert(warmTitle, year, MovieRecord(imdbId = Some(f"tt904$pass%05d"),
            data = Map[Source, SourceData](Multikino -> SourceData(title = Some(s"Warm $pass")))))
        }
        // metadata only: no showtime change, and `movies` no longer stores the slot
        val after = base.copy(data = Map[Source, SourceData](Multikino -> slot.copy(posterUrl = Some("https://poster/f2.png"))))
        split.updateIfPresent(title, year, base, after) shouldBe true
        got.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
        // …and EXACTLY once. One logical change must not re-project twice: the slots cursor
        // is its only channel now, and `movies` is left untouched by a slots-only patch.
        Thread.sleep(3000)   // leave room for a second event to arrive if one were coming
        fanouts.get() shouldBe 1
      } finally handle.foreach(_.close())
    } finally {
      split.delete(title, year); slots.deleteFilm(id)
      split.delete(warmTitle, year); slots.deleteFilm(warmId)
    }
  }

  // The listing read (MongoMovieListingReader) reads `movies.sourceData` straight out of an aggregation, so it is
  // the one reader that does not go through the shared stitch — and a migrated film would
  // list with no cinemas at all.
  it should "stitch slots into the listing read as well" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    import models.SourceData
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val split  = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val title  = "__integration-test-slotlisting__"
    val year   = Some(1912)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    try {
      val slot = SourceData(title = Some("SL"), posterUrl = Some("https://poster/l1.png"),
        showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 6, 19, 0), Some("https://book/sl-1"))))
      split.upsert(title, year, MovieRecord(imdbId = Some("tt0000020"), data = Map[Source, SourceData](Multikino -> slot)))

      val listed = new services.movies.MongoMovieListingReader(Some(db), Some(slots), titleNormalizer, java.time.Clock.systemUTC()).findAllForListing().find(r => r.id.value == id)
      listed.map(_.record.cinemaData.keySet)                         shouldBe Some(Set(Multikino))
      listed.flatMap(_.record.cinemaData.get(Multikino)).flatMap(_.posterUrl) shouldBe Some("https://poster/l1.png")
      // …still without showtimes, which is the whole point of this read
      listed.flatMap(_.record.cinemaData.get(Multikino)).map(_.showtimes) shouldBe Some(Seq.empty)
    } finally { split.delete(title, year); slots.deleteFilm(id) }
  }

  // Showtimes EXPIRING is what most re-scrapes look like: same film, same metadata, one
  // fewer session because a screening has passed. That must stay a screenings-only write.
  // If the slots split made it also write `movie_slots` — or touch `movies` — every scrape
  // of every film would re-project for nothing, on a clock rather than on a real change.
  it should "keep an expiring-showtimes re-scrape a screenings-only write, with one fanout and no slot write" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    import java.util.concurrent.{CountDownLatch, TimeUnit}
    import java.util.concurrent.atomic.AtomicInteger
    import models.SourceData
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val split  = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val raw    = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val title  = "__integration-test-slotexpiry__"
    val year   = Some(1913)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    // Declared out here, not beside the watcher: the `finally` below cleans them up.
    val warmTitle = "__integration-test-slotexpiry-warm__"
    val warmId    = StoredMovieRecord.keyFor(warmTitle, year, titleNormalizer)
    try {
      val early = Showtime(java.time.LocalDateTime.of(2026, 6, 7, 14, 0), Some("https://book/e-1"))
      val late  = Showtime(java.time.LocalDateTime.of(2026, 6, 7, 20, 0), Some("https://book/e-2"))
      val slot  = SourceData(title = Some("EX"), posterUrl = Some("https://poster/e.png"),
        showtimes = Seq(early, late))
      val base  = MovieRecord(imdbId = Some("tt0000021"), data = Map[Source, SourceData](Multikino -> slot))
      split.upsert(title, year, base)

      val slotsBefore   = slots.findForFilm(id)
      val slotUpdatedAt = Option(Await.result(
        db.withCodecRegistry(services.movies.MovieCodecs.registry)
          .getCollection[services.movies.StoredSlotDto]("movie_slots")
          .find(org.mongodb.scala.model.Filters.eq("filmId", id)).first().toFuture(), SpecTimeouts.Io)).map(_.updatedAt)

      val fanouts = new AtomicInteger(0)
      val got     = new CountDownLatch(1)
      val handle  = split.watchChanges(r => if (r.id.value == id) { fanouts.incrementAndGet(); got.countDown() }, _ => ())
      try {
        // Warm on a SEPARATE film: `fanouts` counting exactly one is the assertion. Warm the
        // `screenings` cursor, the one the change below rides, not just `movies`.
        awaitCursorLive(split, ChangeStreamLiveness.Screenings) { pass =>
          split.upsert(warmTitle, year, MovieRecord(imdbId = Some(f"tt905$pass%05d"),
            data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Warm"),
              showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 9, 0, 0).plusMinutes(pass.toLong), None))))))
        }
        // the 14:00 screening has passed — the scrape returns only the 20:00 one
        val after = base.copy(data = Map[Source, SourceData](Multikino -> slot.copy(showtimes = Seq(late))))
        split.updateIfPresent(title, year, base, after) shouldBe true

        got.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true   // the read model DOES need the change
        Thread.sleep(3000)
        fanouts.get() shouldBe 1                        // …but exactly once, not twice

        scr.findForFilm(id).get(Multikino.displayName).map(_.size) shouldBe Some(1)
        slots.findForFilm(id) shouldBe slotsBefore      // slot CONTENT untouched
        // and not even rewritten — an expiring showtime must not churn movie_slots rows
        val slotUpdatedAfter = Option(Await.result(
          db.withCodecRegistry(services.movies.MovieCodecs.registry)
            .getCollection[services.movies.StoredSlotDto]("movie_slots")
            .find(org.mongodb.scala.model.Filters.eq("filmId", id)).first().toFuture(), SpecTimeouts.Io)).map(_.updatedAt)
        slotUpdatedAfter shouldBe slotUpdatedAt
      } finally handle.foreach(_.close())
    } finally {
      raw.delete(title, year); slots.deleteFilm(id)
      raw.delete(warmTitle, year); slots.deleteFilm(warmId)
    }
  }

  // `upsert` is the whole-record path every scrape merge takes, and replaceFilm rewrites
  // EVERY row of the film. A re-scrape whose slots are unchanged must not churn them —
  // for a film across 471 UK venues that is 471 pointless row writes per scrape, and
  // Mongo write throughput has been the binding constraint on this system before.
  it should "not rewrite unchanged slot rows on a repeat upsert" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository, StoredSlotDto, MovieCodecs}
    import org.mongodb.scala.ObservableFuture
    import models.SourceData
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val split  = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val raw    = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val title  = "__integration-test-slotchurn__"
    val year   = Some(1914)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    def rowStamps() = Await.result(
      db.withCodecRegistry(MovieCodecs.registry).getCollection[StoredSlotDto]("movie_slots")
        .find(org.mongodb.scala.model.Filters.eq("filmId", id)).toFuture(), SpecTimeouts.Io)
      .map(d => d.slotKey -> d.updatedAt).toMap
    try {
      val early = Showtime(java.time.LocalDateTime.of(2026, 6, 8, 14, 0), Some("https://book/c-1"))
      val late  = Showtime(java.time.LocalDateTime.of(2026, 6, 8, 20, 0), Some("https://book/c-2"))
      val slot  = SourceData(title = Some("CH"), posterUrl = Some("https://poster/c.png"), showtimes = Seq(early, late))
      val base  = MovieRecord(imdbId = Some("tt0000022"), data = Map[Source, SourceData](Multikino -> slot))
      split.upsert(title, year, base)
      val before = rowStamps()
      before should not be empty

      // a re-scrape that changed only showtimes — slots identical
      Thread.sleep(50)
      split.upsert(title, year, base.copy(data = Map[Source, SourceData](Multikino -> slot.copy(showtimes = Seq(late)))))
      rowStamps() shouldBe before          // untouched

      // …but a real slot change still writes
      Thread.sleep(50)
      split.upsert(title, year, base.copy(data = Map[Source, SourceData](Multikino -> slot.copy(posterUrl = Some("https://poster/c2.png")))))
      rowStamps() should not be before
      slots.findForFilm(id).get(Multikino.displayName).flatMap(_.posterUrl) shouldBe Some("https://poster/c2.png")
    } finally { raw.delete(title, year); slots.deleteFilm(id) }
  }

  // Slots read-path parity — the generalisation of the bug that shipped. `findAllForListing`
  // reads `movies.sourceData` straight out of an aggregation and so bypassed the shared
  // stitch, listing a migrated film with NO cinemas. Every reader is pinned here rather
  // than just that one, because the failure mode is "a reader forgot to stitch" and the
  // next one added will forget too. The showtimes equivalent below exists because exactly
  // this class of divergence once dropped 129 films.
  it should "return identical slots from findById, findAll, foreachRecord and findAllForListing" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    import models.SourceData
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val split  = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val title  = "__integration-test-slotparity__"
    val year   = Some(1915)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    try {
      val slot = SourceData(title = Some("PA"), posterUrl = Some("https://poster/pa.png"),
        showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 9, 19, 0), Some("https://book/pa-1"))))
      split.upsert(title, year, MovieRecord(imdbId = Some("tt0000023"), data = Map[Source, SourceData](Multikino -> slot)))

      def slotsOf(r: Option[StoredMovieRecord]) =
        r.map(_.record.cinemaData.map { case (src, sd) => src -> sd.posterUrl })

      val viaFindById   = slotsOf(split.findById(FilmId(id)))
      val viaFindAll    = slotsOf(split.findAll().find(r => r.id.value == id))
      var scanned: Option[StoredMovieRecord] = None
      split.foreachRecord(r => if (r.id.value == id) scanned = Some(r)) shouldBe tools.ScanOutcome.Complete
      val viaForeach    = slotsOf(scanned)
      val viaListing    = slotsOf(new services.movies.MongoMovieListingReader(Some(db), Some(slots), titleNormalizer, java.time.Clock.systemUTC()).findAllForListing().find(r => r.id.value == id))

      val expected = Some(Map[Source, Option[String]](Multikino -> Some("https://poster/pa.png")))
      withClue("findById: ")          { viaFindById shouldBe expected }
      withClue("findAll: ")           { viaFindAll  shouldBe expected }
      withClue("foreachRecord: ")     { viaForeach  shouldBe expected }
      withClue("findAllForListing: ") { viaListing  shouldBe expected }
    } finally { split.delete(title, year); slots.deleteFilm(id) }
  }

  // (C) Read-path parity: every corpus reader must agree on a film's showtimes under
  // the split. findAll and foreachRecord diverging (one forgot to stitch) is what
  // dropped 129 films; this guards against ANY future divergence between the readers.
  it should "return identical showtimes from findAll, findById and foreachRecord (read-path parity)" in {
    import services.movies.MongoScreeningsRepository
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val repo   = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val title = "__integration-test-readpath-parity__"
    val year  = Some(1906)
    val id    = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val slot  = SourceData(title = Some("Parity"), showtimes = Seq(
      Showtime(java.time.LocalDateTime.of(2026, 6, 1, 18, 0), Some("https://book/p-1")),
      Showtime(java.time.LocalDateTime.of(2026, 6, 1, 21, 0), Some("https://book/p-2"))))
    repo.upsert(title, year, MovieRecord(imdbId = Some("tt0000015"), data = Map[Source, SourceData](Multikino -> slot)))

    def showtimesVia(r: Option[StoredMovieRecord]) = r.flatMap(_.record.cinemaData.get(Multikino)).map(_.showtimes).getOrElse(Seq.empty)
    val viaFindById = showtimesVia(repo.findById(FilmId(id)))
    val viaFindAll  = showtimesVia(repo.findAll().find(r => r.id.value == id))
    var viaForeach  = Seq.empty[Showtime]
    repo.foreachRecord(r => if (r.id.value == id) viaForeach = r.record.cinemaData.get(Multikino).map(_.showtimes).getOrElse(Seq.empty)) shouldBe tools.ScanOutcome.Complete

    viaFindById.size shouldBe 2
    viaFindAll  shouldBe viaFindById
    viaForeach  shouldBe viaFindById // all three agree — no reader silently strips

    // The count-only scan deliberately does NOT stitch (empty showtimes) — it skips
    // the screenings load. Contract guard so a future "fix" to stitch it (and re-add
    // the per-scan cost) is caught.
    var viaNoStitch = Seq.empty[Showtime]
    repo.foreachRecordWithoutShowtimes(r => if (r.id.value == id) viaNoStitch = r.record.cinemaData.get(Multikino).map(_.showtimes).getOrElse(Seq.empty)) shouldBe tools.ScanOutcome.Complete
    viaNoStitch shouldBe empty

    repo.delete(title, year)
  }

  // `ScreeningsRepository.findAll` now keyset-pages by `_id` (via KeysetScan) instead of
  // pulling the whole `screenings` collection through ONE unbounded `find().toFuture()`.
  // That single cursor recursed the async Mongo driver's read-completion chain
  // (`AsyncSupplier.finish` → `AsyncCompletionHandler` → `SingleResultCallback`) into a
  // StackOverflowError once the collection grew (Sentry KINOWO-19) — and because
  // `StitchedCorpusScan.scanStitched` calls `screenings.findAll()` FIRST, that crash killed
  // the worker's cold-cache rehydrate (findAll reported empty, the pages served no films).
  // The StackOverflow only reproduces against the real driver under a large buffered read,
  // so this guards the fix MECHANISM: with batchSize 2 forcing several page boundaries,
  // findAll returns every seeded slot exactly once, grouped by film — the keyset-paging
  // correctness the refactor introduces.
  it should "page screenings.findAll by _id across batch boundaries, returning every slot exactly once" in {
    import services.movies.MongoScreeningsRepository
    val db     = specDb
    val writer = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    // batchSize 2 forces several page boundaries over the 5 seeded slots.
    val paged  = new MongoScreeningsRepository(Some(db), findAllBatchSize = 2, clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val filmA = StoredMovieRecord.keyFor("__integration-test-scr-page-A__", Some(1908), titleNormalizer)
    val filmB = StoredMovieRecord.keyFor("__integration-test-scr-page-B__", Some(1908), titleNormalizer)
    val st    = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 1, 18, 0), Some("https://book/p")))
    writer.replaceFilm(filmA, Map("aa" -> ListedShowtimes(st, None), "bb" -> ListedShowtimes(st, None), "cc" -> ListedShowtimes(st, None)))
    writer.replaceFilm(filmB, Map("dd" -> ListedShowtimes(st, None), "ee" -> ListedShowtimes(st, None)))

    val all = paged.findAll()
    all.getOrElse(filmA, Map.empty).keySet shouldBe Set("aa", "bb", "cc") // every slot, no skip
    all.getOrElse(filmB, Map.empty).keySet shouldBe Set("dd", "ee")       // …across the boundary
    all.getOrElse(filmA, Map.empty).values.flatten.toSeq shouldBe Seq.fill(3)(st).flatten // no duplicate slot

    writer.deleteFilm(filmA); writer.deleteFilm(filmB)
  }

  // (B) The exact regression, end to end: the read-model RECONCILE reads the corpus
  // via foreachRecord under the split; if that read doesn't stitch, reconcile projects
  // empty showtimes and DELETES the film's web_screenings. Wire the real projector to a
  // split repo + read model, reconcile, and assert the film's screening is RETAINED.
  it should "not prune a split film's web_screenings on reconcile (foreachRecord stitches)" in {
    import services.movies.MongoScreeningsRepository
    import services.readmodel.{MongoReadModelRepository, ReadModelProjector, ReadModelSweeper}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val repo   = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    val rm     = new MongoReadModelRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
    val title  = "__integration-test-reconcile-noprune__"
    val year   = Some(1907)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    var expectedScrIds = Set.empty[String]
    var expectedMovIds = Set.empty[String]
    try {
      // A split film: showtimes go to screenings, movies is stripped. KinoMuranow maps
      // to a city (warszawa) so projection yields a CityScreening; tmdbId makes it
      // readyToProject (the reconcile only projects ready rows).
      repo.upsert(title, year, MovieRecord(imdbId = Some("tt0000012"), tmdbId = Some(500123),
        data = Map[Source, SourceData](KinoMuranow -> SourceData(title = Some("Reconcile"),
          showtimes = Seq(Showtime(java.time.LocalDateTime.of(2026, 6, 1, 18, 0), Some("https://book/rc-1")))))))

      // What the film SHOULD project to (via the stitched findById read path) — the
      // screening ids the reconcile must WRITE and RETAIN. Non-empty proves the film
      // is projectable at all; the reconcile then must produce the same set.
      val projected  = services.readmodel.ReadModelProjection.projectAll(repo.findById(FilmId(id)).get, titleNormalizer)
      expectedScrIds = projected.flatMap(_._2).map(_._id).toSet
      expectedMovIds = projected.map(_._1._id).toSet
      expectedScrIds should not be empty

      // Its clock times only share-card holds, and this projector has no share cards: pinned.
      // A full re-project from foreachRecord (stitched).
      tools.WholeReconcile(ReadModelSweeper(ReadModelProjector(repo, rm, rm, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = java.time.Clock.fixed(java.time.Instant.EPOCH, java.time.ZoneOffset.UTC)).projection))

      // The reconcile RETAINED the film's screenings (pre-fix, foreachRecord returned
      // empty showtimes → projectAll produced 0 → the screenings were pruned/never written).
      rm.findAllScreeningRefsChecked().required.map(_._id).toSet should contain allElementsOf expectedScrIds
    } finally {
      // Tidy the web_* the projector wrote (keyed by the projection-derived ids).
      expectedScrIds.foreach(rm.deleteScreening)
      expectedMovIds.foreach(rm.deleteMovie)
      repo.delete(title, year)
      rm.close()
    }
  }

  it should "leave countries empty when a slot was written without them" in {
    val title = "__integration-test-sourcedata-no-country__"
    val slot  = SourceData()
    repository.upsert(title, None, MovieRecord(
      imdbId = Some("tt0000005"),
      data   = Map[Source, SourceData](Multikino -> slot)
    ))
    val found = repository.findAll().find(r => r.record.imdbId.contains("tt0000005"))
    found should not be empty
    found.get.record.cinemaData(Multikino).countries shouldBe Seq.empty
    found.get.record.countries shouldBe Seq.empty
  }

  // Regression for "Tom i Jerry: Przygoda w muzeum" / "Tom i jerry: przygoda w
  // muzeum": case-only variants of the same Polish title accumulated as
  // separate Mongo rows because documentId was case-preserved. The hourly refresh
  // walks the Caffeine cache (which collapses them) and only ever wrote back
  // to one row, leaving the other(s) frozen at whatever they were when first
  // upserted — including with metacriticUrl/rottenTomatoesUrl set to None for
  // records created before that feature shipped.
  it should "collapse case-variant cleanTitle upserts into a single Mongo row" in {
    val titleCaps = "__integration-test-CASEDEDUPE__"
    val titleLow  = "__integration-test-casededupe__"
    val withUrls = MovieRecord(
      imdbId            = Some("tt0000010"),
      imdbRating        = Some(7.5),
      metascore         = Some(80),
      metacriticUrl     = Some("https://www.metacritic.com/movie/case-dedupe-test"),
      rottenTomatoesUrl = Some("https://www.rottentomatoes.com/m/case_dedupe_test"),
      data = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Case Dedupe Test")))
    )
    val withoutUrls = withUrls.copy(
      metacriticUrl     = None,
      rottenTomatoesUrl = None
    )

    // Upsert UPPER first (with URLs), then LOWER (without). With normalized
    // documentId both writes target the same _id, so the second overwrites.
    repository.upsert(titleCaps, Some(2025), withUrls)
    repository.upsert(titleLow,  Some(2025), withoutUrls)

    val rows = repository.findAll().filter(_.record.imdbId.contains("tt0000010"))
    rows                                  should have size 1
    // Second upsert wins: URLs nulled, which is exactly what made the
    // production case observable.
    rows.head.record.metacriticUrl     shouldBe None
    rows.head.record.rottenTomatoesUrl shouldBe None
  }

  // Regression: `findAll` ran an UNSORTED scan (`c.find()`). Over a collection
  // the worker writes concurrently (resolving TMDB,
  // re-keying years), an unsorted scan can return the same document more than
  // once — and skip others — when an intervening write relocates it mid-scan.
  // On /debug that surfaced as phantom duplicate rows (the same `_id` rendered
  // twice, one a stale pre-write image) that never cleared, plus silently
  // dropped rows. The fix sorts by the immutable, unique `_id` index, whose
  // key-ordered walk returns each document exactly once. The duplication itself only
  // reproduces under live concurrent write load (not deterministically here), so
  // this guards the fix MECHANISM: with the sort, three out-of-order sentinels
  // come back `_id`-ascending; without it the scan yields them in insertion
  // (natural) order.
  //
  // Assert ONLY on these sentinels, not the whole corpus: `findAll` sorts by the
  // STORED `_id`, but `idOf` RE-DERIVES the id from the (possibly programme-
  // decorated) display title — for a real row keyed `follement…|2025` under the
  // "Cykl…" programme, `idOf` yields `cyklzawsze…follement…`, so the two diverge
  // and a corpus-wide order assertion is meaningless. These sentinels carry no
  // sourceData, so their display title IS the id prefix and `idOf` == stored `_id`.
  it should "return rows in _id order (the _id-indexed scan that can't duplicate or skip)" in {
    Seq("c", "a", "b").foreach(s =>
      repository.upsert(s"__integration-test-order-${s}__", None, MovieRecord()))
    val ids = repository.findAll().map(_.id.value).filter(_.startsWith("integrationtestorder"))
    ids        should have size 3 // all three returned — no skip
    ids shouldBe ids.sorted
  }

  // `foreachRecord` pages the cursor by `_id` (keyset pagination) so the read-model
  // reconcile never holds the whole corpus on the heap — the transient that OOM'd the
  // worker's 320m heap. The page boundary is the risk: `_id > lastSeen` must continue
  // without skipping or re-visiting the boundary row. Batch size 2 forces several
  // boundaries over the seeded rows regardless of how many the collection holds (CI
  // seeds only a handful, prod has ~1000), and the keyset invariant is global: every
  // row is visited exactly once (no duplicate even at a boundary), and the seeded
  // sentinels (no skip) all appear, in `_id` order across the boundaries.
  it should "stream every row exactly once across keyset page boundaries (foreachRecord)" in {
    Seq("a", "b", "c", "d", "e").foreach(s =>
      repository.upsert(s"__integration-test-stream-${s}__", None, MovieRecord()))

    val paged    = MongoMovies.watched(
      MovieStoreSources(
        Some(specDb),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System),
      tuning = MovieStoreTuning(findAllBatchSize = 2))
    val streamed = scala.collection.mutable.ListBuffer.empty[String]
    try paged.foreachRecord(r => streamed += r.id.value) finally paged.close()

    streamed.size shouldBe streamed.distinct.size        // no row re-visited at a boundary
    val sentinels = streamed.filter(_.startsWith("integrationteststream"))
    sentinels          should have size 5                // every seeded row visited — no skip/dup
    sentinels.distinct should have size 5
    sentinels          shouldBe sentinels.sorted          // …in _id order across the boundaries
  }

  // `findAll` now pages the cursor by `_id` (the same keyset scan `foreachRecord` uses)
  // instead of pulling the whole corpus through ONE unbounded `find().toFuture()` — that
  // single cursor recursed the async Mongo driver's per-message read-completion chain
  // (`AsyncSupplier.finish` → `AsyncCompletionHandler` → `SingleResultCallback`) deep
  // enough to StackOverflow on a driver I/O thread once the corpus grew large (Sentry
  // KINOWO-19), which crash-looped the worker's cold-cache rehydrate on boot.
  //
  // The StackOverflow itself only reproduces against the real driver under a LARGE
  // buffered corpus — a stack-depth/timing-dependent driver-internal symptom no test
  // layer can force deterministically (matching the `_id`-order test above, whose
  // duplication "only reproduces under live concurrent write load"). So this guards the
  // fix MECHANISM: with batchSize 2 forcing several page boundaries, findAll returns
  // every seeded row exactly once, in `_id` order — the keyset-paging correctness the
  // refactor introduces to findAll.
  it should "page findAll by _id across batch boundaries, returning every row exactly once" in {
    Seq("a", "b", "c", "d", "e").foreach(s =>
      repository.upsert(s"__integration-test-findall-page-${s}__", None, MovieRecord()))

    val paged = MongoMovies.watched(
      MovieStoreSources(
        Some(specDb),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System),
      tuning = MovieStoreTuning(findAllBatchSize = 2))
    val ids   = try paged.findAll().map(_.id.value) finally paged.close()

    ids.size shouldBe ids.distinct.size          // no row re-visited at a page boundary
    val sentinels = ids.filter(_.startsWith("integrationtestfindallpage"))
    sentinels          should have size 5        // every seeded row returned — no skip/dup
    sentinels.distinct should have size 5
    sentinels          shouldBe sentinels.sorted // …in _id order across the boundaries
  }

  /** One recording `ScreeningsMetrics` for the specs below. Three anonymous copies of this
   *  had already appeared, each observing a different slice of the same sink, and a fourth
   *  was owed the moment the trait grew a method — which is how all three broke at once. */
  private class RecordingScreeningsMetrics extends services.movies.ScreeningsMetrics {
    private val ops       = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    private val byOutcome = new java.util.concurrent.ConcurrentHashMap[String, java.util.concurrent.atomic.AtomicInteger]()
    private val coalesced = new java.util.concurrent.atomic.AtomicInteger(0)

    def recordChangeEvent(op: String): Unit = { ops.add(op); () }
    def recordWrite(outcome: String, count: Int): Unit = {
      byOutcome.computeIfAbsent(outcome, _ => new java.util.concurrent.atomic.AtomicInteger(0)).addAndGet(count); ()
    }
    def recordCoalescedChange(): Unit = { coalesced.incrementAndGet(); () }

    def events: Int                 = ops.size
    def wrote(outcome: String): Int = Option(byOutcome.get(outcome)).map(_.get()).getOrElse(0)
    def coalescedCount: Int         = coalesced.get()
    def reset(): Unit               = { ops.clear(); byOutcome.clear(); coalesced.set(0) }
  }

  /** The `movies` cursor's twin of [[RecordingScreeningsMetrics]] — records what it coalesced
   *  onto an already-queued apply (by another movies event, or by a screenings/movie_slots
   *  event sharing the pending set), so a coalescing test can assert on it directly rather
   *  than inferring it from a dispatch count alone. */
  private class RecordingMovieChangeMetrics extends services.movies.ChangeStreamMetrics {
    private val coalesced = new java.util.concurrent.atomic.AtomicInteger(0)
    def recordEvent(op: String): Unit        = ()
    def recordUpdateKind(kind: String): Unit = ()
    def recordCoalescedChange(): Unit        = { coalesced.incrementAndGet(); () }

    def coalescedCount: Int = coalesced.get()
    def reset(): Unit       = coalesced.set(0)
  }

  private def show(hour: Int) =
    Showtime(java.time.LocalDateTime.of(2026, 6, 1, hour, 0), Some(s"https://book/rf-$hour"))

  // The spec's database through `client`'s own connection, so a command listener on it sees the traffic.
  private def screeningsDb(client: MongoClient) =
    client.getDatabase(specDb.name)

  // `replaceFilm` used to cost a blocking `replaceOne` per slot, then a `findForFilm` read,
  // then a blocking `deleteOne` per stale slot — 12 sequential round-trips for a film showing
  // in 10 cinemas, paid on EVERY `MovieRepository.upsert` (i.e. constantly, right through a
  // scrape pass). It is now ONE ordered `bulkWrite`: the slot upserts plus a single
  // `deleteMany` of the slots the write no longer names, which the driver puts on the wire as
  // one `update` command and one `delete` command.
  //
  // THE READ IS BACK, ON PURPOSE, and this test changed with it. It was asserting find=0,
  // which was the right bargain while the only cost of a redundant row was the row: a bulk
  // write of 298 `ReplaceOneModel`s is one round trip either way. It is the WRONG bargain
  // once you count what those rows cost downstream — each one lands in the oplog, rings the
  // `screenings` change stream, and buys `ReadModelProjector` a stitch read plus a full
  // projection of the same film. Prod, 2026-09-04: one venue's changed showtime on a film
  // attached to 298 German cinemas rewrote all 298 rows, six times over, consecutive versions
  // differing only in `updatedAt`. So this now pins the CURRENT trade — one indexed read
  // buying the writes it avoids — and the round-trip collapse it was written for is still
  // pinned beside it: the upserts remain ONE update command, the stale slots ONE delete,
  // never one per slot.
  it should "replace a film's slots in one bulk round-trip, reading once to write only what moved" in {
    import com.mongodb.event.{CommandListener, CommandStartedEvent}
    import com.mongodb.{ConnectionString, MongoClientSettings}
    import services.movies.MongoScreeningsRepository
    import java.util.concurrent.ConcurrentHashMap
    import java.util.concurrent.atomic.AtomicInteger

    val commands = new ConcurrentHashMap[String, AtomicInteger]()
    val listener = new CommandListener {
      override def commandStarted(event: CommandStartedEvent): Unit = {
        commands.computeIfAbsent(event.getCommandName, _ => new AtomicInteger(0)).incrementAndGet(); ()
      }
    }
    def count(name: String): Int = Option(commands.get(name)).map(_.get()).getOrElse(0)

    val client = MongoClient(MongoClientSettings.builder()
      .applyConnectionString(new ConnectionString(mongoTarget.uri.value))
      .addCommandListener(listener).build())
    val sink = new RecordingScreeningsMetrics
    val screenings = new MongoScreeningsRepository(Some(screeningsDb(client)), metrics = sink, clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val film       = "__it-screenings-bulk-roundtrips__"
    try {
      // Seed four slots (this also forces the lazy collection + its createIndex, so those
      // commands land before the counter is reset).
      screenings.replaceFilm(film, Map(
        "A" -> ListedShowtimes(Seq(show(10)), None), "B" -> ListedShowtimes(Seq(show(11)), None), "C" -> ListedShowtimes(Seq(show(12)), None), "STALE" -> ListedShowtimes(Seq(show(13)), None)))
      screenings.findForFilm(film).keySet shouldBe Set("A", "B", "C", "STALE")

      commands.clear(); sink.reset()
      // One changed slot, one unchanged, one brand new — and two slots going stale.
      screenings.replaceFilm(film, Map("A" -> ListedShowtimes(Seq(show(20)), None), "B" -> ListedShowtimes(Seq(show(11)), None), "NEW" -> ListedShowtimes(Seq(show(14)), None)))

      count("find")   shouldBe 1 // ONE indexed read, and it is what the two lines below buy
      count("update") shouldBe 1 // the upserts still ride one bulk update, never one per slot
      count("delete") shouldBe 1 // both stale slots still go in one deleteMany

      // …and the bulk update carries only what moved. The command count cannot see inside it,
      // so the write outcomes are what say so — and they are the same numbers the redundant-
      // write canary publishes, which is the metric this class of problem is diagnosed from.
      sink.wrote("written")   shouldBe 2 // A moved; NEW had no row
      sink.wrote("unchanged") shouldBe 1 // B was already exactly this, so it was not written

      // …and the collapse did not change the result.
      screenings.findForFilm(film) shouldBe Map(
        "A" -> Seq(show(20)), "B" -> Seq(show(11)), "NEW" -> Seq(show(14)))
    } finally { screenings.deleteFilm(film); client.close() }
  }

  // Data-integrity guard for that same collapse. This write path has already destroyed
  // screenings once (a `replaceFilm` handed empty showtimes deleted a film's entire
  // listing), and the new single `deleteMany` — `filmId == X AND slotKey $nin [kept]` —
  // is now the ONLY thing deciding what a whole-record write destroys. Pins every case:
  // new slots, unchanged slots, changed slots, disappeared slots, a slot carrying EMPTY
  // showtimes, an empty `slots` map, a repeat of that empty map, a filmId containing the
  // composite-`_id` separator, and a neighbouring film that must never be touched.
  it should "preserve replaceFilm's exact set semantics without losing screenings" in {
    import services.movies.MongoScreeningsRepository
    val client     = MongoClient(mongoTarget.uri.value)
    val screenings = new MongoScreeningsRepository(Some(screeningsDb(client)), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val film       = "__it-screenings-replace-semantics__"
    val neighbour  = "__it-screenings-replace-neighbour__"
    // A filmId that itself contains the `_id` separator, where `filmId + IdSep + slotKey`
    // can no longer be split back apart — the delete must key off the FIELDS, not the _id.
    val separatorFilm = s"__it-screenings${0x1f.toChar}sep__"
    try {
      screenings.replaceFilm(neighbour, Map("X" -> ListedShowtimes(Seq(show(9)), None)))

      // brand-new slots land
      screenings.replaceFilm(film, Map("A" -> ListedShowtimes(Seq(show(10)), None), "B" -> ListedShowtimes(Seq(show(11)), None)))
      screenings.findForFilm(film) shouldBe Map("A" -> Seq(show(10)), "B" -> Seq(show(11)))

      // A unchanged, B changed, "E" mapped to EMPTY showtimes is STORED (never treated as
      // a delete — `showtimesOf` filters empties out upstream, `replaceFilm` does not).
      screenings.replaceFilm(film, Map("A" -> ListedShowtimes(Seq(show(10)), None), "B" -> ListedShowtimes(Seq(show(12)), None), "E" -> ListedShowtimes(Seq.empty, None)))
      screenings.findForFilm(film) shouldBe Map("A" -> Seq(show(10)), "B" -> Seq(show(12)), "E" -> Seq.empty)

      // repeating the identical write loses nothing (idempotent)
      screenings.replaceFilm(film, Map("A" -> ListedShowtimes(Seq(show(10)), None), "B" -> ListedShowtimes(Seq(show(12)), None), "E" -> ListedShowtimes(Seq.empty, None)))
      screenings.findForFilm(film) shouldBe Map("A" -> Seq(show(10)), "B" -> Seq(show(12)), "E" -> Seq.empty)

      // a separator-carrying filmId is replaced on its own terms
      screenings.replaceFilm(separatorFilm, Map("A" -> ListedShowtimes(Seq(show(8)), None), "B" -> ListedShowtimes(Seq(show(9)), None)))
      screenings.replaceFilm(separatorFilm, Map("B" -> ListedShowtimes(Seq(show(9)), None)))
      screenings.findForFilm(separatorFilm) shouldBe Map("B" -> Seq(show(9)))

      // THE delete vector: an empty `slots` map clears THIS film entirely (`$nin: []`
      // matches every slot)…
      screenings.replaceFilm(film, Map.empty)
      screenings.findForFilm(film) shouldBe empty
      // …and nothing else — the filter never leaves the film.
      screenings.findForFilm(neighbour)     shouldBe Map("X" -> Seq(show(9)))
      screenings.findForFilm(separatorFilm) shouldBe Map("B" -> Seq(show(9)))

      // replacing an already-empty film is a harmless no-op, not an error
      screenings.replaceFilm(film, Map.empty)
      screenings.findForFilm(film) shouldBe empty
    } finally {
      Seq(film, neighbour, separatorFilm).foreach(screenings.deleteFilm)
      client.close()
    }
  }

  // A film mid-migration holds cinemas in BOTH places, and the two genuinely disagree —
  // `MongoStagingFolder` writes the embedded map and no slot rows, `updateIfPresent`
  // writes slot deltas and leaves the embedded map alone. Letting the stored rows shadow
  // the embedded map dropped the cinemas only the embedded map had: on prod PL
  // 2026-07-27, 14 films were being served with fewer cinemas than the corpus held.
  it should "serve a cinema the embedded map has and movie_slots does not" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val title  = "__integration-test-slot-union__"
    val year   = Some(1908)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    try {
      // Write the film with BOTH cinemas and NO slots repository wired — the un-migrated
      // shape, and exactly what the staging fold's in-transaction write leaves behind.
      val embeddedOnly = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(scr),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      embeddedOnly.upsert(title, year, MovieRecord(imdbId = Some("tt0000079"),
        data = Map[Source, SourceData](
          Multikino   -> SourceData(title = Some("from movies")),
          KinoMuranow -> SourceData(title = Some("embedded only")))))
      // …then let a per-slot delta land for ONE of them, as `updateIfPresent` does.
      slots.replaceFilm(id, Map(Multikino.displayName -> SourceData(title = Some("from movie_slots"))))

      val repo = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(scr),
          slots = Some(slots),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      val read = repo.findById(FilmId(id)).map(_.record.cinemaData).getOrElse(Map.empty)
      // the stored row wins the key both carry…
      read.get(Multikino).flatMap(_.title)   shouldBe Some("from movie_slots")
      // …and the cinema only `movies` knows about SURVIVES. Fails before the union rule:
      // the stored rows shadowed the embedded map and this cinema simply vanished.
      read.get(KinoMuranow).flatMap(_.title) shouldBe Some("embedded only")
    } finally { slots.deleteFilm(id); scr.deleteFilm(id) }
  }

  // Once a film's embedded copy is retired, `movies` carries no cinemas at all — so a
  // FAILED slot read decodes to a film with none. That record is what the change-stream
  // fan-out hands the projector, whose `diffScreenings` then deletes every `web_screening`
  // the film has: a transient Mongo blip would empty a live film off the site.
  it should "refuse to decode a migrated film at all when its slot read fails" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository, SlotsRepository, UnreadableSlotsRepository}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val title  = "__integration-test-slot-readfail__"
    val year   = Some(1909)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    try {
      val repo = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(scr),
          slots = Some(slots),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      repo.upsert(title, year, MovieRecord(imdbId = Some("tt0000080"),
        data = Map[Source, SourceData](Multikino -> SourceData(title = Some("live cinema")))))
      // the migrated shape: slots landed, so `movies` dropped its embedded copy
      slots.findForFilm(id)                                    should not be empty
      repo.findById(FilmId(id)).map(_.record.data.size)                shouldBe Some(1)

      // …now the same row, read through a slots repository whose reads fail.
      val blind: SlotsRepository = new UnreadableSlotsRepository
      val blindRepo = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(scr),
          slots = Some(blind),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      // A failed read, NOT a record with an empty `data` map. Fails before the fix: `findById`
      // returned a film with zero cinemas, which the projector treats as "delete them all".
      blindRepo.findByIdChecked(FilmId(id)) shouldBe a[tools.ReadOutcome.Failed]
      an[IllegalStateException] should be thrownBy blindRepo.findById(FilmId(id))
    } finally { slots.deleteFilm(id); scr.deleteFilm(id) }
  }

  // The same refusal one collection over: the screenings read in the same stitch was the
  // UNCHECKED `findForFilm`, so a failed read decoded to a film whose every cinema had no
  // showtimes — the record the projector reads as "delete every web_screening".
  it should "refuse to decode a film at all when its screenings read fails" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository, UnreadableScreeningsRepository}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val title  = "__integration-test-screenings-readfail__"
    val year   = Some(1910)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val when   = java.time.LocalDateTime.of(2026, 9, 24, 20, 0)
    try {
      val repo = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(scr),
          slots = Some(slots),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      repo.upsert(title, year, MovieRecord(imdbId = Some("tt0000082"),
        data = Map[Source, SourceData](Multikino -> SourceData(title = Some("live cinema"), showtimes = Seq(Showtime(when, None))))))
      repo.findById(FilmId(id)).map(_.record.data.values.flatMap(_.showtimes).size) shouldBe Some(1)

      val blindRepo = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(new UnreadableScreeningsRepository(scr)),
          slots = Some(slots),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      // None, NOT the film with its cinema and no showtimes.
      blindRepo.findByIdChecked(FilmId(id)) shouldBe a[tools.ReadOutcome.Failed]
    } finally { slots.deleteFilm(id); scr.deleteFilm(id) }
  }

  // The same refusal in the CORPUS scan. `scanStitched` noticed a page's failed screenings
  // read and reported the scan incomplete — but handed the page's rows on anyway, stitched
  // with no showtimes. Incomplete only stops the prune: `reconcile` PROJECTS every row it is
  // handed, and the catch-up re-projects what `foreachRecordUpdatedSince` reads, so a 60 s
  // read timeout under load took every showtime of that page's films off the read model
  // (HardClusterConvergenceIntegrationSpec, red in a loaded `itAll` on 2026-10-03: "archived
  // listing(s) whose showtimes are NOT served under the film that holds them").
  it should "not hand a corpus scan a film whose screenings read failed" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository, UnreadableScreeningsRepository}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val title  = "__integration-test-scan-screenings-readfail__"
    val year   = Some(1912)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val when   = java.time.LocalDateTime.of(2026, 9, 28, 22, 30)
    try {
      val repo = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(scr),
          slots = Some(slots),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      repo.upsert(title, year, MovieRecord(imdbId = Some("tt0000083"),
        data = Map[Source, SourceData](KinoMuranow -> SourceData(title = Some("live cinema"), showtimes = Seq(Showtime(when, None))))))
      val showtimesOf = (r: StoredMovieRecord) => r.record.data.values.flatMap(_.showtimes).size
      // Positive control: the healthy scan delivers the film WITH its showtime.
      val healthy = scala.collection.mutable.ListBuffer.empty[StoredMovieRecord]
      repo.foreachRecord(r => if (r.id.value == id) healthy += r) shouldBe tools.ScanOutcome.Complete
      healthy.map(showtimesOf) shouldBe Seq(1)

      val blindRepo = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(new UnreadableScreeningsRepository(scr)),
          slots = Some(slots),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      val scans: Seq[(String, (StoredMovieRecord => Unit) => tools.ScanOutcome)] = Seq(
        "foreachRecord"             -> blindRepo.foreachRecord,
        "foreachRecordUpdatedSince" -> blindRepo.foreachRecordUpdatedSince(java.time.Instant.EPOCH))
      scans.foreach { case (scan, run) =>
        val seen     = scala.collection.mutable.ListBuffer.empty[StoredMovieRecord]
        val complete = run(r => if (r.id.value == id) seen += r)
        withClue(s"$scan reported a scan whose screenings read failed as complete: ")(complete.isComplete shouldBe false)
        // Not delivered at all — NOT delivered with its cinema and no showtimes, which a
        // projection reads as "this film is no longer screening there".
        withClue(s"$scan delivered the film stripped of its showtimes: ")(seen.map(showtimesOf) shouldBe empty)
      }
    } finally { repository.delete(title, year); slots.deleteFilm(id); scr.deleteFilm(id) }
  }

  // The same family one collection over, and the one member that never got a checked read.
  // `upsert` re-stitches a cache-STRIPPED record's showtimes back out of `screenings` before
  // writing, because `replaceFilm` deletes every slot the record doesn't name. When that read
  // FAILS it returns empty — indistinguishable from "this film has no screenings" — so every
  // slot looks showtime-less and the delete vector erases the lot, while `movie_slots` keeps
  // the film↔cinema rows and `movies` keeps the film. That is exactly the state prod DE was in
  // on 2026-07-27: 13,201 cinema slots, only 2,609 with a screenings doc, zero the other way,
  // film count flat and every city still present while ~80% of upcoming showtimes vanished.
  it should "keep a film's showtimes when the screenings read fails under a whole-record write" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository, UnreadableScreeningsRepository}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val title  = "__integration-test-unreadable-screenings__"
    val year   = Some(1912)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val when   = java.time.LocalDateTime.now().plusDays(1).withHour(20).withMinute(0).withSecond(0).withNano(0)
    try {
      // A live film showing at two cinemas, written through the real repository.
      val healthy = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          screenings = Some(scr),
          slots = Some(slots),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      healthy.upsert(title, year, MovieRecord(imdbId = Some("tt0000082"), tmdbId = Some(4244),
        data = Map[Source, SourceData](
          Multikino   -> SourceData(title = Some("Unreadable"), showtimes = Seq(Showtime(when, None))),
          KinoMuranow -> SourceData(title = Some("Unreadable"), showtimes = Seq(Showtime(when, None))))))
      scr.findForFilm(id).keySet should have size 2

      // The record as the CACHE holds it: showtimes stripped, digest kept — the shape every
      // ordinary enrichment/merge write carries. Now the screenings read fails.
      val stripped = ShowtimesDigest.stripForCache(
        MovieRecord(imdbId = Some("tt0000082"), tmdbId = Some(4244), data = Map[Source, SourceData](
          Multikino   -> SourceData(title = Some("Unreadable"), showtimes = Seq(Showtime(when, None))),
          KinoMuranow -> SourceData(title = Some("Unreadable"), showtimes = Seq(Showtime(when, None))))))
      val blind = MongoMovies.watched(
        MovieStoreSources(
          Some(db),
          java.time.Clock.systemUTC(),
          slots = Some(slots),
          screenings = Some(new UnreadableScreeningsRepository(scr)),
          normalizer = titleNormalizer,
          stopwatch = _root_.tools.Stopwatch.System))
      blind.upsert(title, year, stripped)

      // Neither cinema stopped screening — the read just failed. Before the fix both were
      // deleted here and only the slot rows survived.
      withClue(s"screenings now: ${scr.findForFilm(id).keySet}: ")(
        scr.findForFilm(id).keySet should have size 2)
    } finally { slots.deleteFilm(id); scr.deleteFilm(id) }
  }

  // Every ordinary enrichment/merge write carries the CACHE's shape — showtimes stripped,
  // `showtimesDigest` + `showtimeStartMinutes` stamped. The latter is an `IArray[Int]` the
  // BSON registry has no codec for, and because the repository's writes are Try-guarded the
  // failure was only a WARN: on 2026-09-23 the UK + US convergence legs lost the merged
  // "RBO Cinema Season 2026-27: Tosca" row this way and re-keyed it on the next settle.
  it should "persist a cache-stripped record through upsert, slots included" in {
    import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
    val db     = specDb
    val scr    = new MongoScreeningsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val slots  = new MongoSlotsRepository(Some(db), clock = java.time.Clock.systemUTC(), stopwatch = _root_.tools.Stopwatch.System)
    val title  = "__integration-test-rbo-cinema-season-2026-27-tosca__"
    val year   = Some(1941)
    val id     = StoredMovieRecord.keyFor(title, year, titleNormalizer)
    val when   = java.time.LocalDateTime.now().plusDays(1).withHour(19).withMinute(15).withSecond(0).withNano(0)
    val repository = MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        java.time.Clock.systemUTC(),
        screenings = Some(scr),
        slots = Some(slots),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))
    try {
      val live = MovieRecord(imdbId = Some("tt0033177"), data = Map[Source, SourceData](
        Multikino -> SourceData(title = Some("RBO Cinema Season 2026-27: Tosca"), showtimes = Seq(Showtime(when, None)))))
      repository.upsert(title, year, live)
      // A slot that CHANGED (here its synopsis), so `movie_slots` has to take the row.
      val synopsis = "Puccini's thriller, live from Covent Garden."
      repository.upsert(title, year, ShowtimesDigest.stripForCache(live.copy(imdbRating = Some(6.0),
        data = live.data.view.mapValues(_.copy(synopsis = Some(synopsis))).toMap)))

      val stored = repository.findById(FilmId(id)).map(_.record)
      stored.flatMap(_.imdbRating) shouldBe Some(6.0)
      stored.flatMap(_.cinemaData.get(Multikino)).flatMap(_.synopsis) shouldBe Some(synopsis)
      scr.findForFilm(id).keySet should have size 1
    } finally { slots.deleteFilm(id); scr.deleteFilm(id); repository.delete(title, year) }
  }

  // The change stream used to open with `request(Long.MaxValue)` while the apply that
  // consumes it is ONE thread doing a blocking stitch read per event. Producer and
  // consumer were coupled by nothing, so a consumer slower than the write rate grew an
  // unbounded queue of fully decoded documents — bounded only by heap. It never bit in
  // prod (the apply keeps up at ~30 ops/s in-cluster) but a local dev server, whose
  // every stitch read crosses an ssh tunnel, is exactly the slow-consumer case.
  //
  // Pin it where it is observable: block the apply thread outright, write well past the
  // demand window, and require the backlog to stop at the window. Before backpressure
  // this reached the write count; after it, the driver stops pulling until the apply
  // drains. The window is injected small so this costs a handful of writes, not 256.
  it should "stop reading ahead once the apply thread stalls, instead of queueing without bound" in {
    import java.util.concurrent.{CountDownLatch, TimeUnit}

    val Window = 4
    val Writes = 20
    val bounded = MongoMovies.watched(
      MovieStoreSources(
        Some(specDb),
        java.time.Clock.systemUTC(),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System),
      feed = ChangeFeedOptions(changeDemandWindow = Window))
    val release = new CountDownLatch(1)
    val applying = new CountDownLatch(1)

    // Runs ON the apply thread: the first event parks there and never yields, so every
    // later event can only sit in the queue behind it.
    val handle = bounded.watchChanges(
      onUpsert = _ => { applying.countDown(); release.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS); () },
      onDelete = _ => ()
    )
    handle should not be empty // requires a replica set

    try {
      // ⚠️ THE NAP HERE COULD PRODUCE A FALSE PASS, not just a false failure. If the
      // cursor was still opening, some of the writes below were never delivered at all
      // -- and the backlog is small precisely when nothing arrived, which is the shape
      // of a PASS. Establishing by delivery removes that reading: the apply thread parks
      // on the FIRST event it gets, so `applying` firing proves both that the cursor is
      // open and that everything written after it can only queue.
      awaitStreamLive("the first event reaching the apply thread",
                      applying.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
        bounded.upsert("__integration-test-backpressure-warm__", Some(1903),
                       MovieRecord(imdbId = Some(f"tt906$pass%05d")))
      }
      (1 to Writes).foreach { n =>
        bounded.upsert(s"__integration-test-backpressure-${n}__", Some(1903), MovieRecord(imdbId = Some(f"tt000021$n%02d")))
      }
      // Give the driver every chance to run ahead — that is the failure being excluded.
      Thread.sleep(3000)

      withClue(s"backlog after $Writes writes behind a stalled apply: ")(
        bounded.changeApplyBacklog should be <= Window)
    } finally {
      release.countDown()
      handle.foreach(_.close())
      (1 to Writes).foreach(n => bounded.delete(s"__integration-test-backpressure-${n}__", Some(1903)))
      bounded.delete("__integration-test-backpressure-warm__", Some(1903))
      bounded.close()
    }
  }

}
