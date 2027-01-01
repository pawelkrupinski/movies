package services

import org.mongodb.scala.{Document, SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.UptimeMonitor.{BucketStore, bucketTimestamp}

import java.time.{Clock, Instant, ZoneOffset}
import scala.jdk.CollectionConverters.*

/** What a process reads of the buckets another process wrote: the boot hydrate adds them to its own, the
 *  serving app's poll sets them, and a poll leaves alone a bucket this process holds unflushed changes for.
 *  Runs against a real Mongo: the reads are `find`s over the stored documents. */
class UptimeSyncIntegrationSpec extends AnyFlatSpec with Matchers with tools.IsolatedDatabaseSuite {

  protected def databasePurpose: String = "uptime-sync"

  private val now    = Instant.parse("2026-06-01T10:00:00Z")
  private val clock  = Clock.fixed(now, ZoneOffset.UTC)
  private val slot   = bucketTimestamp(now.toEpochMilli)
  private def collection = isolated.database.getCollection[Document]("uptimeBuckets")

  private def stored(service: String, at: Long, successes: Int): Document =
    Document("service" -> service, "bucket" -> new java.util.Date(at), "successes" -> successes, "failures" -> 1,
      "errors" -> Seq("boom"), "fallback" -> true, "thin" -> true)

  private def sync(store: BucketStore) = new UptimeSync(store, (_, _) => (), clock, _ => ())

  "The boot hydrate" should "add the stored buckets to what the process already recorded" in {
    await(collection.insertMany(Seq(stored("hydrated", slot, 4), Document("bucket" -> new java.util.Date(slot)))).toFuture())
    val store = new BucketStore()
    val bucket = UptimeMonitor.bucketAt(UptimeMonitor.bucketsOf(store, "hydrated"), slot)
    bucket.successes.set(1)
    sync(store).hydrate(collection)

    bucket.successes.get shouldBe 5
    bucket.failures.get shouldBe 1
    bucket.errors.asScala.toSeq shouldBe Seq("boom")
    bucket.fallback.get shouldBe true
    bucket.thin.get shouldBe true
    store.size shouldBe 1
  }

  "The poll" should "set a bucket another process wrote, and keep what this process has not flushed" in {
    await(collection.insertMany(Seq(stored("polled", slot, 7), stored("dirty", slot, 9))).toFuture())
    val store = new BucketStore()
    val dirty = UptimeMonitor.bucketAt(UptimeMonitor.bucketsOf(store, "dirty"), slot)
    dirty.successes.set(2)
    dirty.dirty.set(true)

    sync(store).poll(collection) shouldBe tools.TickRun.Completed

    UptimeMonitor.bucketsOf(store, "polled").get(slot).successes.get shouldBe 7
    dirty.successes.get shouldBe 2
  }
}
