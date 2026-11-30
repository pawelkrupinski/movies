package services

import services.corpus.CorpusCensus
import tools.SpecClock.given

import tools.SpecTimeouts

import com.mongodb.{ConnectionString, MongoClientSettings}
import com.mongodb.event.{CommandListener, CommandStartedEvent, CommandSucceededEvent}
import models.{CinemaCityKinepolis, Helios, HeliosMagnolia, Multikino, MovieRecord, Showtime, Source, SourceData}
import org.bson.BsonDocument
import org.mongodb.scala.{MongoClient, MongoDatabase, SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.metrics.worker.{WorkerCitySeasonMetrics, WorkerCorpusMetrics, WorkerShowtimesMetrics, WorkerSlotFanoutMetrics, WorkerSourceFilmsMetrics}
import modules.moviestore.{MongoMovies, MovieStoreSources}
import services.movies.{BootCorpusReader, CaffeineMovieCache, MongoScreeningsRepository, MongoSlotsRepository}
import services.movies.SingleCountryNormalizer.titleNormalizer
import services.readmodel.{BootCorpusStudy, MongoReadModelRepository, ReadModelProjector, ReadModelSweeper}

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.Await
import scala.jdk.CollectionConverters._

/**
 * A worker boot reads the corpus ONCE. Its whole-corpus readers — the cache hydrate, the read-model
 * projector's missing-card check (and its learning) and the corpus census's first pass — each read
 * every film with its `movie_slots` and `screenings`, three times in a boot's first two minutes
 * (worker-us, 2026-10-04: 9.4 s + 4.0 s + 12.5 s). Now the hydrate hands its read to the projector,
 * and the census counts the cache, reading nothing at all.
 *
 * Against a real split store, counting the documents Mongo returns per collection: the in-memory
 * repository has no side collections and no wire to count on. Each boot is measured both ways —
 * no handover (each reader reads for itself: the hydrate, the projector's slots-only check, and its
 * learning read off the boot thread) and the handover — so the gain is a number.
 */
class BootCorpusReadOnceIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  private val Films    = 300
  private val cinemas  = Seq[Source](Multikino, Helios, HeliosMagnolia, CinemaCityKinepolis)
  private val showtime = (film: Int, n: Int) => Showtime(java.time.LocalDateTime.parse("2031-06-12T10:00").plusDays(n.toLong).plusMinutes(film.toLong),
    bookingUrl = Some(s"https://book/$film/$n"))

  /** Documents Mongo returned, per collection, from `find` and `getMore`. */
  private val SlotsLag = 150L

  private final class Returned extends CommandListener {
    private val collectionOf = new ConcurrentHashMap[Int, String]()
    val byCollection = new ConcurrentHashMap[String, AtomicLong]()
    override def commandStarted(event: CommandStartedEvent): Unit = event.getCommandName match {
      case "find"    => collectionOf.put(event.getRequestId, event.getCommand.getString("find").getValue); ()
      case "getMore" => collectionOf.put(event.getRequestId, event.getCommand.getString("collection").getValue); ()
      case _         => ()
    }
    override def commandSucceeded(event: CommandSucceededEvent): Unit = Option(collectionOf.remove(event.getRequestId)).foreach { collection =>
      // A stitched scan reads a page's `movie_slots` on a thread of its own while it reads the page's `screenings` (see
      // `StitchedCorpusScan.scanStitched`): a page's slots come in last here, as they can on a busy machine — where a
      // boot judged done by its screenings alone was measured before its last slots page was counted (3400 of 3600).
      if (collection == "movie_slots") Thread.sleep(SlotsLag)
      val cursor = event.getResponse.getDocument("cursor", new BsonDocument())
      val batch  = if (cursor.containsKey("firstBatch")) cursor.getArray("firstBatch") else cursor.getArray("nextBatch", new org.bson.BsonArray())
      byCollection.computeIfAbsent(collection, _ => new AtomicLong()).addAndGet(batch.size().toLong); ()
    }
    def of(collection: String): Long = Option(byCollection.get(collection)).fold(0L)(_.get())
    def reset(): Unit = byCollection.clear()
    def summary: String = byCollection.asScala.toSeq.sortBy(_._1).map { case (c, n) => s"$c=${n.get}" }.mkString(", ")
  }

  private def withDatabase(label: String)(body: (MongoDatabase, Returned) => Unit): Unit = {
    val returned = new Returned
    val client = MongoClient(MongoClientSettings.builder()
      .applyConnectionString(new ConnectionString(mongoTarget.uri.value))
      .codecRegistry(MongoClient.DEFAULT_CODEC_REGISTRY)
      .addCommandListener(returned).build())
    val db = client.getDatabase(tools.IntegrationCorpusDatabase.named(mongoTarget, label))
    try body(db, returned)
    finally { Await.result(db.drop().toFuture(), SpecTimeouts.Io); client.close() }
  }

  private def repositoryOn(db: MongoDatabase) =
    MongoMovies.watched(
      MovieStoreSources(
        Some(db),
        _root_.tools.SpecClock.Pinned,
        screenings = Some(new MongoScreeningsRepository(Some(db), clock = _root_.tools.SpecClock.Pinned, stopwatch = _root_.tools.Stopwatch.System)),
        slots = Some(new MongoSlotsRepository(Some(db), clock = _root_.tools.SpecClock.Pinned, stopwatch = _root_.tools.Stopwatch.System)),
        normalizer = titleNormalizer,
        stopwatch = _root_.tools.Stopwatch.System))

  /** One worker boot's corpus readers, as `WorkerWiring` builds and starts them, until `done`; how long it took. */
  private def boot(db: MongoDatabase, handOver: Boolean, done: () => Boolean = () => true): Long = {
    val started    = System.nanoTime()
    val repository = repositoryOn(db)
    val readModel  = new MongoReadModelRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
    val study      = new BootCorpusStudy(titleNormalizer)
    val projector  = ReadModelProjector(repository, readModel, readModel, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = _root_.tools.SpecClock.Pinned)
    val projectorBoot = new services.readmodel.ReadModelBoot(projector, services.readmodel.ReadModelProjectorFixtures.scheduler(), bootStudy = Some(study))
    val sweeper    = ReadModelSweeper(projector.projection)
    val readers: Seq[BootCorpusReader] = if (handOver) Seq(study) else Nil
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned,
      mirror = new services.movies.CorpusMirror(bootReaders = readers, threadPools = tools.ThreadPools.Unmanaged, sleep = tools.Sleep.Blocking))
    projectorBoot.prepare(sweeper)
    val registry = new io.prometheus.metrics.model.registry.PrometheusRegistry()
    val census   = new CorpusCensus(cache, WorkerCorpusMetrics.gauge(registry), WorkerSourceFilmsMetrics.gauge(registry),
      WorkerShowtimesMetrics.gauge(registry), WorkerSlotFanoutMetrics.gauge(registry), WorkerCitySeasonMetrics.gauge(registry), "pl", models.City.all, _root_.tools.SpecClock.Pinned, threadPools = tools.ThreadPools.Unmanaged)
    census.start()
    org.scalatest.concurrent.Eventually.eventually(org.scalatest.concurrent.Eventually.timeout(SpecTimeouts.Settle)) {
      census.reading().subset(WorkerCorpusMetrics.Subset.Total) shouldBe Films
      done() shouldBe true
    }
    val took = (System.nanoTime() - started) / 1000000
    census.stop(); projectorBoot.stop(); cache.stop(); repository.close()
    took
  }

  "a worker boot" should "read the corpus once, where its readers read it three times" in withDatabase("boot-corpus-read-once") { (db, returned) =>
    val repository = repositoryOn(db)
    (1 to Films).foreach { film =>
      repository.upsert(s"Film $film", Some(2024), MovieRecord(tmdbId = Some(film), data = cinemas.map { cinema =>
        cinema -> SourceData(title = Some(s"Film $film"), filmUrl = Some(s"https://site/$film"), showtimes = (1 to 8).map(showtime(film, _)))
      }.toMap))
    }
    // The last process projected the corpus: the boot's check finds nothing to heal, so every
    // `movies` document a boot reads is one of its corpus scans.
    val readModel = new MongoReadModelRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
    ReadModelSweeper(ReadModelProjector(repository, readModel, readModel, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = _root_.tools.SpecClock.Pinned).projection).reconcile()
    repository.close()

    boot(db, handOver = true)               // warm the JVM, so neither measured boot pays for it
    returned.reset()
    val (slots, screenings) = (Films * cinemas.size, Films * cinemas.size)
    // Until the projector's learning read, off the boot thread, has read its last page — slots and screenings both: the
    // two are read side by side, so either can come in last.
    val before = boot(db, handOver = false, done = () =>
      returned.of("movies") >= 3L * Films && returned.of("movie_slots") >= 3L * slots && returned.of("screenings") >= 2L * screenings)
    val readBefore = (returned.of("movies"), returned.of("movie_slots"), returned.of("screenings"))
    info(s"before: ${before}ms, returned ${returned.summary}")

    returned.reset()
    val after = boot(db, handOver = true)
    val readAfter = (returned.of("movies"), returned.of("movie_slots"), returned.of("screenings"))
    info(s"after: ${after}ms, returned ${returned.summary}")

    readBefore shouldBe ((3L * Films, 3L * slots, 2L * screenings))   // hydrate, slots-only check, learning; the census reads nothing
    readAfter  shouldBe ((1L * Films, 1L * slots, 1L * screenings))   // the hydrate alone
  }
}
