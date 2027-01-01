package integration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.enrichment.{MongoOmdbAttemptStore, OmdbAttempt}
import tools.Eventually.eventually
import tools.IsolatedMongoDatabase

/** The OMDb backoff stamps read back in ONE read: the daily sweep pre-loads them instead of a `find` a candidate row. */
class MongoOmdbAttemptStoreIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {
  private val at = tools.SpecClock.Pinned.instant()

  "MongoOmdbAttemptStore.all" should "return every recorded attempt with its level, keyed by film" in {
    IsolatedMongoDatabase.withDatabase(mongoTarget, "omdb-attempts-all") { db =>
      val store = new MongoOmdbAttemptStore(Some(db))
      store.record("anora|2024", 3, at)
      store.record("dune|2021", 1, at.plusSeconds(60))
      eventually(store.all().keySet shouldBe Set("anora|2024", "dune|2021"))
      store.all() shouldBe Map("anora|2024" -> OmdbAttempt(at, 3), "dune|2021" -> OmdbAttempt(at.plusSeconds(60), 1))
    }
  }
}
