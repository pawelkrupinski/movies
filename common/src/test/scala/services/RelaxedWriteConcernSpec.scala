package services

import com.mongodb.WriteConcern
import org.mongodb.scala.MongoClient
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import modules.moviestore.{MongoMovies, MovieStoreSources}
import services.readmodel.MongoReadModelRepository
import services.movies.SingleCountryNormalizer.titleNormalizer

/**
 * The `movies` collection and the derived read-model collections are written with
 * a relaxed `w:1, j:false` write concern: both are cheaply rebuildable (`movies`
 * by the next scrape, the read model by the read-model sweeper's reconcile), so skipping
 * the journal sync cuts per-write cost on the shared-CPU Mongo without risking
 * unrecoverable data. Mirrors the trade `MongoTaskQueue` already makes.
 *
 * A collection's configured write concern is pure config — readable without any
 * Mongo I/O — so we point the repos at a client that never connects (unroutable
 * port, fast server-selection timeout; the lazy index creation just times out and
 * is swallowed) and read it back. Fails before the change (default journaled
 * concern), passes after.
 */
class RelaxedWriteConcernSpec extends AnyFlatSpec with Matchers {

  private val relaxed = WriteConcern.W1.withJournal(false)
  private def neverConnects =
    MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200").getDatabase("test")

  "MongoMovieRepository" should "write the `movies` collection with w:1 j:false" in {
    MongoMovies.repository(
      MovieStoreSources(
        sharedDb = Some(neverConnects),
        clock = _root_.tools.SpecClock.Pinned,
        normalizer = titleNormalizer,
        stopwatch = new _root_.tools.Stopwatch(() => 0L), screenings = None, slots = None)).collectionWriteConcern shouldBe Some(relaxed)
  }

  "MongoReadModelRepository" should "write the derived collections with w:1 j:false" in {
    new MongoReadModelRepository(Some(neverConnects), stopwatch = new _root_.tools.Stopwatch(() => 0L)).collectionWriteConcerns.distinct shouldBe Seq(relaxed)
  }
}
