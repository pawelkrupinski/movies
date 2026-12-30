package services

import org.mongodb.scala.MongoClient
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.cinemas.common.FilmDetail
import services.resolution.MongoResolutionStore
import services.sharecards.MongoFacebookRescrapeStore
import services.config.MongoEnvOverrideStore
import services.tasks.{MongoChunkScrapeStore, MongoTaskQueue}
import services.venuepages.{MongoVenuePageStore, VenuePageKey}

/** Worker stores against a Mongo that refuses at once (port 1): the ERROR line of each failed write or index, which
 *  infra's WorkerErrorLogRate counts. Someone reads the line and acts on it, so its text and level are asserted. */
class MongoStoreErrorLogsSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {
  private val client = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
  private def database = client.getDatabase("unreachable")
  override protected def afterAll(): Unit = try client.close() finally super.afterAll()

  private def errors[A](store: Class[A], count: Int = 1)(body: => Unit): Seq[String] =
    _root_.tools.LogCapture.errorsAwaiting(store.getName, count)(body)

  "a venue page the store could not land" should "be logged at ERROR with its id" in {
    val lines = errors(classOf[MongoVenuePageStore])(new MongoVenuePageStore(database).land(VenuePageKey("group", "page-1"), FilmDetail()))
    thePoint {
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq("venue_pages write failed for group|page-1")
    }
  }

  "the facebook rescrapes' index the store could not make" should "be logged at ERROR" in {
    val lines = errors(classOf[MongoFacebookRescrapeStore])(new MongoFacebookRescrapeStore(database.getCollection("facebook_rescrapes")))
    thePoint {
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq("facebook_rescrapes index creation failed")
    }
  }

  "a scrape run the store could not start, and its index" should "be logged at ERROR, the claim, its stale replacement and the index" in {
    val lines = errors(classOf[MongoChunkScrapeStore], count = 3) {
      val store = new MongoChunkScrapeStore(Some(database))
      store.startRun("kino", Seq("k1"), java.time.Instant.EPOCH, scala.concurrent.duration.DurationInt(1).hour) shouldBe None
    }
    thePoint {
      lines.map(_.takeWhile(_ != ':')).sorted shouldBe Seq("scrape-run index creation failed", "startRun insert for kino failed", "startRun replace for kino failed")
    }
  }

  "a resolution forget the store could not run" should "be logged at ERROR with its collection and title" in {
    val store = new MongoResolutionStore(Some(database), "tmdb_resolutions", _root_.tools.SpecClock.Pinned,
      services.movies.SingleCountryNormalizer.titleNormalizer, new _root_.tools.TtlIndexMismatches)
    val lines = errors(classOf[MongoResolutionStore])(store.removeForFilm("Dune") shouldBe 0)
    thePoint {
      lines.filter(_.startsWith("Resolution forget failed")).map(_.takeWhile(_ != ':')) shouldBe Seq("Resolution forget failed for tmdb_resolutions/'Dune'")
    }
  }

  "a task queue the store cannot reach" should "log its index, an enqueue, a raise and an amend at ERROR, each naming its task" in {
    val lines = errors(classOf[MongoTaskQueue], count = 4) {
      val queue = new MongoTaskQueue(Some(database))
      queue.enqueue(models.TaskType.ImdbRating, "imdb|x", Map.empty, java.time.Instant.EPOCH, None, scala.concurrent.duration.DurationInt(1).second)
      queue.raise("imdb|x", java.time.Instant.EPOCH) shouldBe false
      queue.amendWaiting("imdb|x", Map("a" -> "b")) shouldBe false
    }
    thePoint {
      lines.map(_.takeWhile(_ != ':')).sorted shouldBe
        Seq("Task queue index creation failed", "TaskQueue.amendWaiting(imdb|x) failed", "TaskQueue.enqueue(imdb|x) failed", "TaskQueue.raise(imdb|x) failed")
    }
  }

  "an env override the store could not write" should "be logged at ERROR and not applied" in {
    var applied = true
    val lines = errors(classOf[MongoEnvOverrideStore]){ applied = new MongoEnvOverrideStore(Some(database)).set("SOME_KNOB", "1") }
    thePoint {
      (applied, lines.map(_.takeWhile(_ != ':'))) shouldBe (false, Seq("EnvOverrideStore.set(SOME_KNOB) failed, not applied"))
    }
  }

  "an index the store cannot create" should "be logged at ERROR with the label, namespace and keys, and reported not in place" in {
    var outcome: _root_.tools.MongoIndex.Outcome = _root_.tools.MongoIndex.Outcome.Present
    val lines = _root_.tools.LogCapture.errorsThisThread(_root_.tools.MongoIndex.getClass.getName.stripSuffix("$")) {
      outcome = _root_.tools.MongoIndex.ensure(database, "things", org.mongodb.scala.model.Indexes.ascending("a"),
        org.mongodb.scala.model.IndexOptions(), "ThingStore", _ => ())
    }
    thePoint {
      outcome.getClass.getSimpleName shouldBe "NotInPlace"
      lines.map(_.take(60)) shouldBe Seq("ThingStore: index on unreachable.things {\"a\": 1} could not b")
    }
  }

  // WorkerErrorLogRate: retired task rows stay queued (and counted as waiting) while the sweep cannot read or delete them.
  "a task queue whose retired-type sweep cannot reach the store" should "log the sweep's failure at ERROR, after the reap's own failure is thrown" in {
    val lines = errors(classOf[MongoTaskQueue], count = 2) {
      val queue = new MongoTaskQueue(Some(database))
      an[Exception] should be thrownBy queue.reapExpiredLeases(java.time.Instant.EPOCH)
    }
    thePoint {
      lines.map(_.takeWhile(_ != ':')).sorted shouldBe Seq("Task queue index creation failed", "TaskQueue retired-type sweep failed")
    }
  }

  // WorkerErrorLogRate: without the compound index every boot's hydrate pages through a COLLSCAN in an IXSCAN costume.
  "the freshness store's compound index it could not create" should "be logged at ERROR" in {
    val lines = errors(classOf[services.freshness.MongoFreshnessStore])(new services.freshness.MongoFreshnessStore(Some(database), sleep = _ => ()))
    thePoint {
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq("Freshness index create failed")
    }
  }

  "a TTL index the store cannot create" should "be logged at ERROR naming the collection" in {
    val lines = errors(classOf[_root_.tools.MongoStoreDocuments]) {
      _root_.tools.MongoStoreDocuments.of(database.getCollection("things"), expiry = Some(_root_.tools.DocumentExpiry("at", scala.concurrent.duration.DurationInt(1).hour)))
    }
    thePoint {
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq("things TTL index not created")
    }
  }

  // The uptime monitor's boot work runs on a thread of its own, so each line is awaited; a store that cannot be
  // reached leaves the history unloaded and the TTL unreaped: someone acts (WorkerErrorLogRate counts these lines).
  private def uptimeMonitorOver(database: org.mongodb.scala.MongoDatabase) =
    new UptimeMonitor(Some(database), clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())

  "an uptime history the monitor could not hydrate" should "be logged at ERROR with the attempts it made" in {
    val lines = _root_.tools.LogCapture.errorsAwaiting(classOf[UptimeSync].getName, 1)(uptimeMonitorOver(database))
    thePoint {
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq(s"Uptime hydrate failed after ${UptimeMonitor.HydrateMaxAttempts} attempts")
    }
  }

  "the uptime monitor's compound index it could not create" should "be logged at ERROR" in {
    val lines = _root_.tools.LogCapture.errorsAwaiting(classOf[UptimeMonitor].getName, 1)(uptimeMonitorOver(database))
    thePoint {
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq("Uptime compound index creation failed")
    }
  }

  // The write is a saving, never an input -- but it is synchronous (an Await in the store), so a store down for good
  // shows only here, and the page is parsed again on every scrape.
  "a page memo the store could not write" should "be logged at ERROR with its cinema and chunk key" in {
    val memo  = new services.tasks.MongoChunkPageMemo(Some(database))
    val lines = errors(classOf[services.tasks.MongoChunkPageMemo])(
      memo.remember("kino", "2026-10-02", services.tasks.ChunkPageMemo.Entry("1:2", "1", "slice"), _root_.tools.SpecClock.PinnedInstant))
    thePoint {
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq("scrape_chunk_pages write for kino/2026-10-02 failed")
    }
  }
}
