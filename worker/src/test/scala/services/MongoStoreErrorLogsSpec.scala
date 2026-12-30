package services

import org.mongodb.scala.MongoClient
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.cinemas.common.FilmDetail
import services.resolution.MongoResolutionStore
import services.sharecards.MongoFacebookRescrapeStore
import services.tasks.MongoChunkScrapeStore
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
    val store = new MongoResolutionStore(Some(database), "tmdb_resolutions", java.time.Clock.systemUTC(),
      services.movies.SingleCountryNormalizer.titleNormalizer, new _root_.tools.TtlIndexMismatches)
    val lines = errors(classOf[MongoResolutionStore])(store.removeForFilm("Dune") shouldBe 0)
    thePoint {
      lines.filter(_.startsWith("Resolution forget failed")).map(_.takeWhile(_ != ':')) shouldBe Seq("Resolution forget failed for tmdb_resolutions/'Dune'")
    }
  }
}
