package integration

import java.util.concurrent.atomic.AtomicInteger
import tools.{GetOnlyHttpFetch, SpecTimeouts}

import org.mongodb.scala.{ObservableFuture, SingleObservableFuture}
import org.mongodb.scala.model.Filters
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.MongoCachingDetailFetch
import tools.Eventually.eventually

import scala.concurrent.Await
import scala.concurrent.duration._

/**
 * Live test of `MongoCachingDetailFetch` against real Mongo: two instances
 * sharing one collection (standing in for two worker servers) must fetch the
 * underlying URL only once — the cross-server detail dedup the in-process cache
 * can't give. Requires MONGODB_URI; skips otherwise. Runs in a database of
 * its own, dropped in afterAll.
 */
class MongoCachingDetailFetchIntegrationSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  // A database of its own (`IsolatedMongoDatabase` refuses a real cluster), dropped in afterAll.
  private val isolated = tools.IsolatedMongoDatabase.open(mongoTarget, "caching-detail-fetch")
  private val db       = isolated.database
  private val collName = services.MongoCachingDetailFetch.Collection
  private val Chain    = services.DetailCacheChain("test-chain")

  override protected def afterAll(): Unit = try isolated.drop() finally super.afterAll()

  private class CountingFetch extends GetOnlyHttpFetch {
    private val calls = new AtomicInteger(0)
    /** The underlying fetches so far, as a number: asserting on the `AtomicInteger` itself never equals an Int. */
    def gets: Int = calls.get
    protected def counted(): Unit = { calls.incrementAndGet(); () }
    override def get(url: String): String = { counted(); s"<html>$url</html>" }
  }

  /** Wait until the fire-and-forget store has landed in Mongo (the doc is keyed
   *  by `_id == url`), polling rather than racing a fixed sleep — a 300ms sleep
   *  lost the race on a slow CI Mongo, so the second instance missed the cache
   *  and re-fetched, failing `gets == 1` intermittently. */
  private def awaitStored(url: String): Unit = { storedDocument(s"${Chain.name}|$url"); () }

  /** The cache document under `id`, polled for until the fire-and-forget store lands. */
  private def storedDocument(id: String): org.mongodb.scala.Document = {
    def read = Await.result(db.getCollection(collName).find(Filters.eq("_id", id)).headOption(), SpecTimeouts.Io)
    eventually(withClue(s"$id never stored: ")(read should not be empty))
    read.get
  }

  "Two MongoCachingDetailFetch instances sharing a collection" should "fetch the underlying only once for the same URL" in {
    val url   = s"https://chain/film/${System.nanoTime()}"
    val under = new CountingFetch
    val serverA = new MongoCachingDetailFetch(under, Some(db), 1.hour, Chain, ttlMismatches = new tools.TtlIndexMismatches, clock = tools.MongoTtlSpecClock.Pinned)
    val serverB = new MongoCachingDetailFetch(under, Some(db), 1.hour, Chain, ttlMismatches = new tools.TtlIndexMismatches, clock = tools.MongoTtlSpecClock.Pinned)

    serverA.get(url) shouldBe s"<html>$url</html>" // fetches + stores
    awaitStored(url)                               // wait out the fire-and-forget store (no race)
    serverB.get(url) shouldBe s"<html>$url</html>" // served from Mongo — no new underlying fetch

    under.gets shouldBe 1
  }

  it should "hand the second server the first one's content type and answering legs" in {
    val url   = s"https://chain/reply/${System.nanoTime()}"
    val leg   = new GetOnlyHttpFetch { override def get(url: String): String = "<html>page</html>"
      override def getReply(url: String, headers: Map[String, String]): tools.HttpReply =
        tools.HttpReply("<html>page</html>", Some("text/html"), List("proxy")) }
    val serverA = new MongoCachingDetailFetch(leg, Some(db), 1.hour, Chain, ttlMismatches = new tools.TtlIndexMismatches, clock = tools.MongoTtlSpecClock.Pinned)
    val serverB = new MongoCachingDetailFetch(new CountingFetch, Some(db), 1.hour, Chain, ttlMismatches = new tools.TtlIndexMismatches, clock = tools.MongoTtlSpecClock.Pinned)

    serverA.getReply(url, Map.empty)
    awaitStored(url)
    serverB.getReply(url, Map.empty) shouldBe tools.HttpReply("<html>page</html>", Some("text/html"), List("proxy"))
  }

  it should "re-fetch a different URL (cache is per-URL)" in {
    val under = new CountingFetch
    val server = new MongoCachingDetailFetch(under, Some(db), 1.hour, Chain, ttlMismatches = new tools.TtlIndexMismatches, clock = tools.MongoTtlSpecClock.Pinned)
    server.get(s"https://chain/a/${System.nanoTime()}")
    server.get(s"https://chain/b/${System.nanoTime()}")
    under.gets shouldBe 2
  }

  /** The point of the Mongo cache is that one server's knowledge spares the fleet, and
   *  that has to include "this page is gone". 98 permanently-missing detail pages in the
   *  Polish corpus were being re-fetched by every server on every pass, and the films
   *  they belong to never got the year/director their TMDB resolution is gated on. */
  "A permanently-missing detail page" should "be fetched once fleet-wide, not once per server" in {
    val url   = s"https://chain/film/gone-${System.nanoTime()}"
    val under = new CountingFetch {
      override def get(u: String): String = { counted(); throw new tools.HttpStatusException(404, "GET", u, None) }
    }
    val serverA = new MongoCachingDetailFetch(under, Some(db), 1.hour, Chain, ttlMismatches = new tools.TtlIndexMismatches, clock = tools.MongoTtlSpecClock.Pinned)
    val serverB = new MongoCachingDetailFetch(under, Some(db), 1.hour, Chain, ttlMismatches = new tools.TtlIndexMismatches, clock = tools.MongoTtlSpecClock.Pinned)

    a [tools.HttpStatusException] should be thrownBy serverA.get(url)
    awaitStored(url)
    a [tools.HttpStatusException] should be thrownBy serverB.get(url)
    a [tools.HttpStatusException] should be thrownBy serverA.get(url)
    under.gets shouldBe 1
  }

  it should "keep its status, so callers still see a 404 rather than a generic failure" in {
    val url   = s"https://chain/film/gone-status-${System.nanoTime()}"
    val under = new CountingFetch {
      override def get(u: String): String = { counted(); throw new tools.HttpStatusException(410, "GET", u, None) }
    }
    val server = new MongoCachingDetailFetch(under, Some(db), 1.hour, Chain, ttlMismatches = new tools.TtlIndexMismatches, clock = tools.MongoTtlSpecClock.Pinned)
    a [tools.HttpStatusException] should be thrownBy server.get(url)
    awaitStored(url)
    the [tools.HttpStatusException] thrownBy server.get(url) should have (Symbol("code") (410))
  }

  /** ONE collection holds every chain's cache, each chain with its own TTL. A TTL index's expiry is the
   *  collection's, so the TTL rides on each DOCUMENT instead (`expireAt`, under one index expiring at that
   *  instant): Helios's 2h and Cinema City's 6h can share it, which per-collection indexes could not —
   *  two chains asking for one meant one expiry silently losing. */
  "Chains with different TTLs" should "share the one collection, each document expiring on its own chain's TTL" in {
    val helios      = new MongoCachingDetailFetch(new CountingFetch, Some(db), 2.hours, services.DetailCacheChain("helios"), new tools.TtlIndexMismatches, tools.MongoTtlSpecClock.Pinned)
    val cinemaCity  = new MongoCachingDetailFetch(new CountingFetch, Some(db), 6.hours, services.DetailCacheChain("cinema-city"), new tools.TtlIndexMismatches, tools.MongoTtlSpecClock.Pinned)
    val (h, c)      = (s"https://helios.pl/api/movie/${System.nanoTime()}", s"https://www.cinema-city.pl/filmy/${System.nanoTime()}")
    helios.get(h); cinemaCity.get(c)
    def lifetime(id: String): Long = {
      val d = storedDocument(id)
      (d("expireAt").asDateTime.getValue - d("fetchedAt").asDateTime.getValue) / 1000
    }
    lifetime(s"helios|$h") shouldBe 2.hours.toSeconds
    lifetime(s"cinema-city|$c") shouldBe 6.hours.toSeconds
    awaitExpireAtIndex()
  }

  it should "not serve a document past its expireAt, though the TTL reaper has not removed it yet" in {
    val url   = s"https://chain/film/stale-${System.nanoTime()}"
    val under = new CountingFetch
    Await.result(db.getCollection(collName).insertOne(org.mongodb.scala.Document("_id" -> s"${Chain.name}|$url", "body" -> "<html>stale</html>",
      "fetchedAt" -> new java.util.Date(0L), "expireAt" -> new java.util.Date(1000L))).toFuture(), SpecTimeouts.Io)
    new MongoCachingDetailFetch(under, Some(db), 1.hour, Chain, new tools.TtlIndexMismatches, tools.MongoTtlSpecClock.Pinned).get(url) shouldBe s"<html>$url</html>"
    under.gets shouldBe 1
  }

  "A cached detail page's expiry" should "be stamped from the injected clock, not the host's" in {
    val url   = s"https://chain/film/clocked-${System.nanoTime()}"
    val now   = tools.MongoTtlSpecClock.Pinned
    new MongoCachingDetailFetch(new CountingFetch, Some(db), 1.hour, Chain, new tools.TtlIndexMismatches, now).get(url)
    val stored = storedDocument(s"${Chain.name}|$url")
    stored.get("fetchedAt").map(_.asDateTime().getValue) shouldBe Some(now.millis())
    stored.get("expireAt").map(_.asDateTime().getValue) shouldBe Some(now.millis() + 1.hour.toMillis)
  }

  it should "be judged against the injected clock, so a page past it is re-fetched" in {
    val url   = s"https://chain/film/clock-expired-${System.nanoTime()}"
    val now   = tools.MongoTtlSpecClock.Pinned
    new MongoCachingDetailFetch(new CountingFetch, Some(db), 1.hour, Chain, new tools.TtlIndexMismatches, now).get(url)
    awaitStored(url)
    val later = new CountingFetch
    new MongoCachingDetailFetch(later, Some(db), 1.hour, Chain, new tools.TtlIndexMismatches,
      java.time.Clock.offset(now, java.time.Duration.ofHours(2))).get(url)
    later.gets shouldBe 1
  }

  /** The index is built on a daemon thread, so poll for it rather than race a sleep. */
  private def awaitExpireAtIndex(): Unit = {
    def current: Option[Long] =
      Await.result(db.getCollection(collName).listIndexes().toFuture(), SpecTimeouts.Io)
        .find(_.get("key").exists(_.asDocument().containsKey("expireAt")))
        .flatMap(_.get("expireAfterSeconds")).map(_.asNumber().longValue())
    eventually(current shouldBe Some(0L))
    ()
  }

  /** The cache's oplog cost: every refresh past a document's expiry re-inserts it whole, and a
   *  Flicks film page is ~230-370 KB of HTML (measured 2026-10-12: `kinowo_us.detail_cache`
   *  ~300 KB per insert, 107 MB/h of oplog). Gzipped, the same page is ~25 KB. */
  "A cached detail page" should "be stored compressed, a recorded Flicks film page well under its raw size" in {
    val page  = clients.tools.FixtureFile.read("test/resources/fixtures/flicks/www.flicks.us/movie/pans-labyrinth.html")
    val url   = s"https://www.flicks.us/movie/pans-labyrinth/${System.nanoTime()}"
    val fetch = new MongoCachingDetailFetch(new CountingFetch { override def get(u: String): String = { counted(); page } },
      Some(db), 1.hour, Chain, new tools.TtlIndexMismatches, tools.MongoTtlSpecClock.Pinned)
    fetch.get(url) shouldBe page
    val stored = storedDocument(s"${Chain.name}|$url")
    page.getBytes(java.nio.charset.StandardCharsets.UTF_8).length should be > 200_000
    new org.bson.RawBsonDocument(stored.toBsonDocument, new org.bson.codecs.BsonDocumentCodec()).getByteBuffer.remaining() should be < 40_000
  }

  it should "be served back byte-for-byte identical to the page fetched, multi-byte text included" in {
    val page   = clients.tools.FixtureFile.read("test/resources/fixtures/flicks/www.flicks.us/movie/pans-labyrinth.html") + " Zażółć gęślą jaźń 🎬"
    val url    = s"https://www.flicks.us/movie/roundtrip/${System.nanoTime()}"
    val writer = new CountingFetch { override def get(u: String): String = { counted(); page } }
    val reader = new CountingFetch
    new MongoCachingDetailFetch(writer, Some(db), 1.hour, Chain, new tools.TtlIndexMismatches, tools.MongoTtlSpecClock.Pinned).get(url)
    awaitStored(url)
    new MongoCachingDetailFetch(reader, Some(db), 1.hour, Chain, new tools.TtlIndexMismatches, tools.MongoTtlSpecClock.Pinned).get(url) shouldBe page
    reader.gets shouldBe 0
  }

  it should "still serve a document stored before compression, as its plain `body`" in {
    val url   = s"https://chain/film/legacy-${System.nanoTime()}"
    val under = new CountingFetch
    Await.result(db.getCollection(collName).insertOne(org.mongodb.scala.Document("_id" -> s"${Chain.name}|$url", "body" -> "<html>legacy</html>",
      "fetchedAt" -> new java.util.Date(0L), "expireAt" -> java.util.Date.from(tools.MongoTtlSpecClock.Pinned.instant().plusSeconds(3600)))).toFuture(), SpecTimeouts.Io)
    new MongoCachingDetailFetch(under, Some(db), 1.hour, Chain, new tools.TtlIndexMismatches, tools.MongoTtlSpecClock.Pinned).get(url) shouldBe "<html>legacy</html>"
    under.gets shouldBe 0
  }

  /** A rollback runs the code from before compression beside this: it `$set`s a fresh `body` (or `goneStatus`) and
   *  leaves the `bodyGzip` this code wrote, which this code never does — its every write clears both — so a plain
   *  field beside `bodyGzip` is always the newer write, and serving the gzip would serve the stale page. */
  it should "serve what a pre-compression writer stored last over the gzipped body it left beside it" in {
    val url = s"https://chain/film/rollback-${System.nanoTime()}"
    val id  = s"${Chain.name}|$url"
    new MongoCachingDetailFetch(new CountingFetch { override def get(u: String): String = { counted(); "<html>old</html>" } },
      Some(db), 1.hour, Chain, new tools.TtlIndexMismatches, tools.MongoTtlSpecClock.Pinned).get(url)
    storedDocument(id).get("bodyGzip") should not be empty
    // The pre-compression store, exactly: `$set body`, `$unset goneStatus`.
    Await.result(db.getCollection(collName).updateOne(Filters.eq("_id", id), org.mongodb.scala.model.Updates.combine(
      org.mongodb.scala.model.Updates.set("body", "<html>new</html>"), org.mongodb.scala.model.Updates.unset("goneStatus"))).toFuture(), SpecTimeouts.Io)
    val reader = new CountingFetch
    new MongoCachingDetailFetch(reader, Some(db), 1.hour, Chain, new tools.TtlIndexMismatches, tools.MongoTtlSpecClock.Pinned).get(url) shouldBe "<html>new</html>"
    reader.gets shouldBe 0

    // …and its remembered 404 (`$set goneStatus`, `$unset body`), likewise over the gzip.
    Await.result(db.getCollection(collName).updateOne(Filters.eq("_id", id), org.mongodb.scala.model.Updates.combine(
      org.mongodb.scala.model.Updates.set("goneStatus", 404), org.mongodb.scala.model.Updates.unset("body"))).toFuture(), SpecTimeouts.Io)
    the [tools.HttpStatusException] thrownBy new MongoCachingDetailFetch(reader, Some(db), 1.hour, Chain,
      new tools.TtlIndexMismatches, tools.MongoTtlSpecClock.Pinned).get(url) should have (Symbol("code") (404))
  }

  it should "NOT be remembered when the failure is transient, so a 5xx still retries" in {
    val url   = s"https://chain/film/flaky-${System.nanoTime()}"
    val under = new CountingFetch {
      override def get(u: String): String = { counted(); throw new tools.HttpStatusException(503, "GET", u, None) }
    }
    val server = new MongoCachingDetailFetch(under, Some(db), 1.hour, Chain, ttlMismatches = new tools.TtlIndexMismatches, clock = tools.MongoTtlSpecClock.Pinned)
    a [tools.HttpStatusException] should be thrownBy server.get(url)
    a [tools.HttpStatusException] should be thrownBy server.get(url)
    under.gets shouldBe 2
  }
}
