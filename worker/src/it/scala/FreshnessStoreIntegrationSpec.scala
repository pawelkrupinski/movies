package integration

import tools.SpecTimeouts

import org.mongodb.scala.{Document, SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.freshness.MongoFreshnessStore
import tools.IsolatedMongoDatabase

import java.util.Date
import scala.concurrent.Await
import models.FreshnessKind

/**
 * The boot hydrate's enrichment phase (~13k stamps in prod, one per film per source) is now
 * keyset-PAGED, not one unbounded `find(kind != scrape).toFuture()` — that single cursor
 * brushed the 60s timeout and can StackOverflow the async driver as the corpus grows (Sentry
 * KINOWO-19; the same class that emptied the read-model boot seed). The 60s timeout only
 * reproduces at prod scale; this guards the paging MECHANISM — batchSize forced to 2 over 5
 * sentinel stamps (3 pages) must load every stamp into the mirror across page boundaries.
 * Requires MONGODB_URI; skips otherwise.
 */
class FreshnessStoreIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  "MongoFreshnessStore boot hydrate" should "page the enrichment phase across batch boundaries, loading every stamp" in
    IsolatedMongoDatabase.withDatabase(mongoTarget, "freshness-store") { db =>
      val coll = db.getCollection("freshness")
      val ids  = (0 until 5).map(i => s"__it-freshness-page-${i}__")
      val at   = Date.from(tools.SpecClock.Pinned.instant()) // the hydrate loads every stamp, whatever its age
      ids.foreach(id => Await.result(
        coll.insertOne(Document("_id" -> id, "kind" -> FreshnessKind.DetailEnrich.label, "lastFetchedAt" -> at)).toFuture(),
        SpecTimeouts.Io))
      // Construction kicks off the two-phase hydrate on a daemon thread; batchSize 2 → 3 pages.
      val store = new MongoFreshnessStore(Some(db), hydrateBatchSize = 2, sleep = tools.Sleep.Blocking)
      Await.result(store.whenReady(FreshnessKind.DetailEnrich), SpecTimeouts.Io) // restReady = enrichment phase done
      ids.foreach(id => withClue(s"$id should have hydrated across page boundaries: ")(
        store.lastFetchedAt(id) shouldBe defined))
    }

  // The orphan sweep reads the stamps through `retention` and deletes one only while it still carries the stamp read.
  it should "name its rows by stamp for the orphan sweep, and delete one only while it still carries that stamp" in
    IsolatedMongoDatabase.withDatabase(mongoTarget, "freshness-retention") { db =>
      val store = new MongoFreshnessStore(Some(db), sleep = tools.Sleep.Blocking)
      Await.result(store.whenReady(FreshnessKind.CinemaScrape), SpecTimeouts.Io)
      val old = tools.SpecClock.Pinned.instant()
      store.markFresh("detail|old", FreshnessKind.DetailEnrich, old)
      store.markFresh("detail|new", FreshnessKind.DetailEnrich, old.plusSeconds(3600))
      _root_.tools.Eventually.poll(pollMs = 20)(store.retention.stampedBefore(old.plusSeconds(1800)).nonEmpty) shouldBe true
      store.retention.stampedBefore(old.plusSeconds(1800)) shouldBe Seq("detail|old" -> old)
      store.retention.deleteIfStill(Seq("detail|old" -> old.minusSeconds(1))) shouldBe 0
      store.retention.deleteIfStill(Seq("detail|old" -> old)) shouldBe 1
      store.retention.stampedBefore(old.plusSeconds(1800)) shouldBe Nil
    }
}
