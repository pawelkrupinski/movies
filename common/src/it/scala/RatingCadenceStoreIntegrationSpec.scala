package integration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cadence.{InMemoryRatingCadenceStore, MongoRatingCadenceReader, MongoRatingCadenceStore, RatingCadenceReader}
import tools.{Eventually, SpecCleanup}

import java.time.Instant

/** The rating cadence kept in a real Mongo: a fresh process hydrates what an earlier one recorded, the report's
 *  reader picks rows by key, and the orphan sweep sees the rows by when each was last checked. */
class RatingCadenceStoreIntegrationSpec extends AnyFlatSpec with Matchers with tools.IsolatedDatabaseSuite {

  protected def databasePurpose: String = "rating-cadence-store"

  private val checkedAt = Instant.parse("2026-10-01T00:00:00Z")

  "A restarted store" should "hydrate the cadence an earlier one recorded, and the reader select rows by key" in {
    val writer = new MongoRatingCadenceStore(Some(isolated.database))
    SpecCleanup.afterwards(writer.close()) {
      val recorded = writer.record("imdb|tmdb:7", Some("7.1"), checkedAt)
      writer.record("imdb|tmdb:8", Some("6.0"), checkedAt)
      val reader = new MongoRatingCadenceReader(Some(isolated.database))
      // `record` writes in the background and a store hydrates once: a restart before both rows are stored misses one for good
      Eventually.eventually(reader.all().map(_._1) shouldBe Seq("imdb|tmdb:7", "imdb|tmdb:8"))
      reader.forKeys(Seq("imdb|tmdb:7", "imdb|tmdb:9")).keySet shouldBe Set("imdb|tmdb:7")

      val restarted = new MongoRatingCadenceStore(Some(isolated.database))
      SpecCleanup.afterwards(restarted.close()) {
        Eventually.eventually(restarted.statsFor("imdb|tmdb:7") shouldBe Some(recorded))
        Eventually.eventually(restarted.statsFor("imdb|tmdb:8") should not be empty)
      }
      reader.forKeys(Nil) shouldBe Map.empty
    }
  }

  "A reader with nothing behind it" should "answer no rows" in {
    RatingCadenceReader.empty.all() shouldBe Nil
    RatingCadenceReader.empty.forKeys(Seq("imdb|tmdb:7")) shouldBe Map.empty
    new MongoRatingCadenceReader(None).all() shouldBe Nil
    new MongoRatingCadenceReader(None).forKeys(Seq("imdb|tmdb:7")) shouldBe Map.empty
  }

  "The orphan sweep's view of the in-memory store" should "list each row by when it was last checked" in {
    val store = new InMemoryRatingCadenceStore
    store.record("imdb|tmdb:7", Some("7.1"), checkedAt)
    store.retention.stampedBefore(checkedAt.plusSeconds(1)).map(_._1) shouldBe Seq("imdb|tmdb:7")
    store.retention.stampedBefore(checkedAt) shouldBe Nil
  }
}
