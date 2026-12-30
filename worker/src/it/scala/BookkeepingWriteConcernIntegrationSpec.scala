package integration

import models.{AttemptOutcome, EnrichmentAttempt}
import org.mongodb.scala.Document
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.{Millis, Span}
import services.attempts.MongoEnrichmentAttemptStore
import services.facebook.MongoFacebookSlots
import services.schedule.{MongoScheduledRunStore, OccurrenceId}
import services.sharecards.{MongoFacebookRescrapeStore, RescrapeEntry, RescrapeTarget}
import services.tmdb.{MongoTmdbDocuments, TmdbKind}
import services.{DetailCacheChain, MongoCachingDetailFetch, UptimeMonitor}

import scala.concurrent.duration.*

/** Collections that are savings, never inputs -- a crash losing the last ~100 ms of their writes only repeats a fetch, a
 *  task or a sample -- are written `{w:1, j:false}` ([[tools.MongoWriteConcerns.Bookkeeping]]), not prod's implicit
 *  w:majority, which on its single node waited for the journal flush on each write (2026-12-30 slow log over 19 h:
 *  uptimeBuckets 2,101 writes / 794 s, facebook_rescrapes 1,105 / 443 s, tmdb_queries 1,041 / 346 s, scheduled_runs 628 /
 *  235 s, enrichment_attempts 817 / 303 s, detail_cache 266 / 100 s). Each case reads the write concern the server
 *  received. `venue_pages` is NOT here: it records what the film rows took of a page (`landed`), an input. */
class BookkeepingWriteConcernIntegrationSpec extends AnyFlatSpec with Matchers with Eventually with tools.IntegrationMongoSuite {
  private val pinned = tools.MongoTtlSpecClock.Pinned

  private def settled(concerns: () => Seq[String]): Seq[String] = {
    eventually(timeout(tools.SpecTimeouts.Settle), interval(Span(100, Millis)))(concerns() should not be empty)
    concerns().distinct
  }

  "the uptime buckets" should "be written with the bookkeeping write concern" in {
    withWriteConcerns("uptime-concern") { (db, concerns) =>
      val monitor = new UptimeMonitor(Some(db), clock = pinned, sleep = _ => ())
      monitor.recordSuccess("concern-service")
      monitor.close() // flushes the dirty bucket
      settled(concerns) shouldBe Seq(BookkeepingConcern)
    }
  }

  "the detail cache" should "be written with the bookkeeping write concern" in {
    withWriteConcerns("detail-cache-concern") { (db, concerns) =>
      val cache = new MongoCachingDetailFetch(new clients.tools.ScriptedByUrlHttpFetch(url => s"<html>$url</html>"), Some(db), 1.hour, DetailCacheChain("concern"), new tools.TtlIndexMismatches, pinned)
      cache.get("https://chain/film/1")
      settled(concerns) shouldBe Seq(BookkeepingConcern)
    }
  }

  "the enrichment attempts" should "be written with the bookkeeping write concern" in {
    withWriteConcerns("attempts-concern") { (db, concerns) =>
      new MongoEnrichmentAttemptStore(Some(db)).record("filmweb|tmdb:1", EnrichmentAttempt(pinned.instant(), 5L, AttemptOutcome.Unchanged))
      settled(concerns) shouldBe Seq(BookkeepingConcern)
    }
  }

  "the scheduled runs" should "be claimed with the bookkeeping write concern" in {
    withWriteConcerns("scheduled-runs-concern") { (db, concerns) =>
      new MongoScheduledRunStore(db.getCollection[Document]("scheduled_runs"), pinned).claim(OccurrenceId("concern@1"))
      concerns().distinct shouldBe Seq(BookkeepingConcern)
    }
  }

  "the Facebook rescrapes" should "be written with the bookkeeping write concern" in {
    withWriteConcerns("facebook-rescrapes-concern") { (db, concerns) =>
      val store = new MongoFacebookRescrapeStore(db.getCollection[Document](MongoFacebookSlots.Collection))
      store.add(Seq(RescrapeEntry("pl", RescrapeTarget.Page("https://kinowo.net/f/1", previewed = true), pinned.instant())))
      concerns().distinct shouldBe Seq(BookkeepingConcern)
    }
  }

  "the TMDB queries" should "be written with the bookkeeping write concern, the films and people with the default" in {
    withWriteConcerns("tmdb-queries-concern") { (db, concerns) =>
      val documents = new MongoTmdbDocuments(db)
      documents.put(TmdbKind.Query, Seq("q1" -> org.bson.BsonDocument.parse("""{"ids": []}""")))
      concerns().distinct shouldBe Seq(BookkeepingConcern)
      documents.put(TmdbKind.Film, Seq("1" -> org.bson.BsonDocument.parse("""{"record": {}}""")))
      concerns().distinct should contain ("null")
    }
  }
}
