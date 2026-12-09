package integration

import services.schedule.OccurrenceId

import tools.SpecTimeouts

import org.mongodb.scala.ObservableFuture
import org.mongodb.scala.bson.collection.immutable.Document
import org.scalatest.BeforeAndAfterAll
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.{Millis, Span}
import services.schedule.{MongoScheduledRunStore, ScheduledRunStore}

import scala.concurrent.Await

/**
 * Live test of `MongoScheduledRunStore` against real MongoDB. Requires
 * MONGODB_URI; skips otherwise so CI without secrets keeps passing.
 *
 * Runs in a database of its own, dropped in `afterAll`.
 */
class ScheduledRunStoreIntegrationSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with Eventually with tools.IntegrationMongoSuite {

  // A database of its own (`IsolatedMongoDatabase` refuses a real cluster), dropped in afterAll.
  private val isolated = tools.IsolatedMongoDatabase.open(mongoTarget, "scheduled-run-store")
  private val coll     = isolated.database
    .getCollection[Document]("__integration_test_scheduled_runs")

  private val store: ScheduledRunStore = new MongoScheduledRunStore(coll, clock = _root_.tools.MongoTtlSpecClock.Pinned)

  override protected def afterAll(): Unit = try isolated.drop() finally super.afterAll()

  "MongoScheduledRunStore.claim" should "grant a never-before-seen occurrence exactly once" in {
    val id = OccurrenceId("it-claim-once-1")
    store.claim(id) shouldBe true
    store.claim(id) shouldBe false // same occurrence id → loser
  }

  it should "grant distinct occurrence ids independently" in {
    store.claim(OccurrenceId("it-distinct-a")) shouldBe true
    store.claim(OccurrenceId("it-distinct-b")) shouldBe true
  }

  it should "stamp a claim's claimedAt — what its TTL ages it by — with the store's clock" in {
    store.claim(OccurrenceId("it-stamped")) shouldBe true
    val claim = Await.result(coll.find(org.mongodb.scala.model.Filters.eq("_id", "it-stamped")).toFuture(), SpecTimeouts.Io)
    claim.flatMap(_.get("claimedAt")).map(_.asDateTime().getValue) shouldBe Seq(_root_.tools.MongoTtlSpecClock.Pinned.millis())
  }

  it should "create a 48h TTL index on claimedAt so old claims self-expire" in {
    // The index is built fire-and-forget on a daemon thread at construction.
    eventually(timeout(SpecTimeouts.Settle), interval(Span(200, Millis))) {
      val indexes    = Await.result(coll.listIndexes().toFuture(), SpecTimeouts.Io)
      val ttlIndex   = indexes.find(_.get("key").exists(_.asDocument().containsKey("claimedAt")))
      val ttlSeconds = ttlIndex.flatMap(_.get("expireAfterSeconds")).map(_.asNumber().longValue())
      ttlSeconds.shouldBe(Some(48L * 3600L))
    }
  }
}
