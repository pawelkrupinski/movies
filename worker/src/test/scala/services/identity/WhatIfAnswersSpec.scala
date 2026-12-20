package services.identity

import services.tmdb.{InMemoryTmdbDocuments, TmdbKind}
import tools.SpecPool
import clients.tools.FixtureFile
import models.{Country, TmdbId}
import org.bson.{BsonDocument, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters._
import services.identity.vocabulary.{Answer, CandidateQuery, PosterHash, PosterQuestion}
import services.identity.measures.PosterEvidence
import tools.ThePoint.thePoint

/** Where a what-if's answers come from ([[WhatIfAnswers]]): a question the mirror's store lacks is asked of the real
 *  service once, through the worker's own client and parser, filed into the LOCAL store (never the mirror) keyed as
 *  production keys it, and read from there by every later run; offline, it stays the gap it is. */
class WhatIfAnswersSpec extends AnyFlatSpec with Matchers with tools.ScratchDirectories {
  import WhatIfAnswers.{DiskTmdbDocuments, Layered, Throttled}

  private val clock   = java.time.Clock.fixed(java.time.Instant.parse("2026-11-05T12:00:00Z"), java.time.ZoneOffset.UTC)
  private val poland  = Country.all.find(_.code == "pl").get
  private val query   = CandidateQuery.Title("Lalka")
  // TMDB's answer to a title search, as recorded (test/resources/fixtures/tmdb/search_lalka_2026.json)
  private val search  = FixtureFile.read("test/resources/fixtures/tmdb/search_lalka_2026.json")
  private def scratch(): Path = tempDirectory("what-if-answers")

  private def modelLookups(source: WhatIfAnswers.Source): IdentityLookups =
    tools.ProdLookupInputs.lookups(source.docs, Nil, Nil, source.live, poland, clock)

  "a live what-if" should "ask TMDB a search the mirror lacks once, file it in the local store, and answer a later run from there" in {
    val dir    = scratch()
    val mirror = new InMemoryTmdbDocuments
    val wire   = tools.RoutingHttpFetch.getOnly(Seq("/search/movie" -> search))
    val first  = modelLookups(WhatIfAnswers.live(mirror, dir, wire, settings.TmdbApiKey("replay"), poland, clock)).candidates(query)
    first.isAnswered shouldBe true
    first.answered.get should not be empty
    wire.calls.count(_._2.contains("/search/movie")) shouldBe 1
    mirror.size(TmdbKind.Query) shouldBe 0
    // a later run: a fresh process over the same store, every request refused
    val again = modelLookups(WhatIfAnswers.live(mirror, dir, clients.tools.FailingHttpFetch.dead("tmdb"), settings.TmdbApiKey("replay"), poland, clock))
      .candidates(query)
    thePoint {
      again shouldBe first
    }
  }

  "an offline what-if" should "leave a search the mirror lacks unanswered, asking nothing" in {
    modelLookups(WhatIfAnswers.offline(new InMemoryTmdbDocuments, poland, clock)).candidates(query) shouldBe Answer.Unknown
  }

  "a cached what-if" should "answer from what an earlier live run filed, asking nothing" in {
    val dir    = scratch()
    val mirror = new InMemoryTmdbDocuments
    val first  = modelLookups(WhatIfAnswers.live(mirror, dir, tools.RoutingHttpFetch.getOnly(Seq("/search/movie" -> search)),
      settings.TmdbApiKey("replay"), poland, clock)).candidates(query)
    modelLookups(WhatIfAnswers.cached(mirror, dir, poland, clock)).candidates(query) shouldBe first
    modelLookups(WhatIfAnswers.cached(mirror, scratch(), poland, clock)).candidates(query) shouldBe Answer.Unknown
  }

  "a what-if's stage sources" should "ask the country's agreement families live, and none offline" in {
    val live = WhatIfAnswers.live(new InMemoryTmdbDocuments, scratch(), clients.tools.FailingHttpFetch.dead("sites"), settings.TmdbApiKey("replay"), poland, clock)
    live.stage.sources.keySet shouldBe tools.UnmatchedClusters.familiesOf(poland).toSet
    WhatIfAnswers.offline(new InMemoryTmdbDocuments, poland, clock).stage.sources shouldBe empty
  }

  "the layered store" should "read the mirror first and write only to the local store" in {
    val mirror = new InMemoryTmdbDocuments
    val local  = new InMemoryTmdbDocuments
    mirror.put(TmdbKind.Query, Seq("q1" -> new BsonDocument("from", new BsonString("mirror"))))
    local.put(TmdbKind.Query, Seq("q1" -> new BsonDocument("from", new BsonString("local")), "q2" -> new BsonDocument("from", new BsonString("local"))))
    val layered = new Layered(mirror, local)
    layered.get(TmdbKind.Query, Seq("q1", "q2")).map { case (id, d) => id -> d.getString("from").getValue } shouldBe Map("q1" -> "mirror", "q2" -> "local")
    layered.put(TmdbKind.Query, Seq("q3" -> new BsonDocument()))
    thePoint {
      mirror.size(TmdbKind.Query) shouldBe 1
      local.size(TmdbKind.Query) shouldBe 3
    }
  }

  "a live what-if" should "re-ask a film's posters its own code calls out of date, and read the mirror's where it calls them fresh" in {
        // filed by prod: film 1 under a cap of 4 (cut: today's cap is higher, TMDB may keep more), film 2 under today's cap
    def filed(cap: Int, hashes: Int) = new BsonDocument("hashes", new org.bson.BsonArray((1 to hashes).map(h => new org.bson.BsonInt64(h.toLong)).asJava))
      .append("cap", new org.bson.BsonInt32(cap)).append(services.tmdb.TmdbStore.FetchedAt, new org.bson.BsonInt64(clock.millis()))
    val mirror = new InMemoryTmdbDocuments
    mirror.put(TmdbKind.Family, Seq("poster|film|1" -> filed(4, 4), "poster|film|2" -> filed(PosterEvidence.FilmPosters, PosterEvidence.FilmPosters)))
    val source  = WhatIfAnswers.live(mirror, scratch(), clients.tools.FailingHttpFetch.dead("tmdb"), settings.TmdbApiKey("replay"), poland, clock)
    val posters = new services.agreementasks.PosterAnswerStore(new services.tmdb.FamilyAnswerStore(source.docs, clock), clock)
    // film 1: the mirror's cut document is hidden, so the stage asks again, files into the local store and reads that
    posters.film(TmdbId(1)) shouldBe Answer.Unknown
    posters.fresh(PosterQuestion.Film(TmdbId(1))) shouldBe false
    posters.file(PosterQuestion.Film(TmdbId(1)), (1 to 6).map(h => services.agreementasks.HashedPoster(s"/p$h.jpg", PosterHash(h.toLong))))
    // film 2: fresh to this code, so the mirror's is read even over another side's re-ask in the shared local store
    posters.file(PosterQuestion.Film(TmdbId(2)), (1 to 16).map(h => services.agreementasks.HashedPoster(s"/p$h.jpg", PosterHash(h.toLong))))
    thePoint {
      posters.film(TmdbId(1)).answered.get should have size 6
      posters.film(TmdbId(2)).answered.get should have size PosterEvidence.FilmPosters.toLong
      mirror.get(TmdbKind.Family, Seq("poster|film|1"))("poster|film|1").getArray("hashes").size shouldBe 4
    }
  }

  "a live what-if" should "settle a venue poster the mirror holds out of date once it is given up on, asking it no more" in {
    val url    = "https://cdn.example.org/dead.jpg"
    val old    = java.time.Clock.fixed(clock.instant().minus(java.time.Duration.ofDays(400)), java.time.ZoneOffset.UTC)
    val mirror = new InMemoryTmdbDocuments
    mirror.put(TmdbKind.Family, Seq(s"poster|venue|$url" -> new BsonDocument("hashes", org.bson.BsonNull.VALUE)
      .append("unread", org.bson.BsonBoolean.TRUE).append(services.tmdb.TmdbStore.FetchedAt, new org.bson.BsonInt64(old.millis()))))
    val source  = WhatIfAnswers.live(mirror, scratch(), clients.tools.FailingHttpFetch.dead("tmdb"), settings.TmdbApiKey("replay"), poland, clock)
    val posters = new services.agreementasks.PosterAnswerStore(new services.tmdb.FamilyAnswerStore(source.docs, clock), clock)
    posters.fresh(PosterQuestion.Venue(url)) shouldBe false
    posters.file(PosterQuestion.Venue(url), Nil)  // its fetch failed for good: given up on, filed as unread
    thePoint {
      posters.fresh(PosterQuestion.Venue(url)) shouldBe true
    }
  }

  "the mirror's own-fresh view" should "withhold an out-of-date film's posters from every answer read, forward the rest, and refuse a write" in {
    val old    = java.time.Clock.fixed(clock.instant().minus(java.time.Duration.ofDays(400)), java.time.ZoneOffset.UTC)
    def filed(at: java.time.Clock) = new BsonDocument("hashes", new org.bson.BsonArray(Seq[org.bson.BsonValue](new org.bson.BsonInt64(1L)).asJava))
      .append("cap", new org.bson.BsonInt32(PosterEvidence.FilmPosters)).append(services.tmdb.TmdbStore.FetchedAt, new org.bson.BsonInt64(at.millis()))
    val mirror = new InMemoryTmdbDocuments
    mirror.put(TmdbKind.Family, Seq("poster|film|1" -> filed(old), "poster|film|2" -> filed(clock), "other" -> filed(old)))
    mirror.put(TmdbKind.Query, Seq("poster|film|1" -> filed(old)))
    val own = new WhatIfAnswers.OwnFreshPosters(mirror, clock)
    val ids = Seq("poster|film|1", "poster|film|2", "other")
    own.get(TmdbKind.Family, ids).keySet shouldBe Set("poster|film|2", "other")
    own.answers(TmdbKind.Family, ids).keySet shouldBe Set("poster|film|2", "other")
    own.answersReadThrough(TmdbKind.Family, ids).keySet shouldBe Set("poster|film|2", "other")
    own.get(TmdbKind.Query, Seq("poster|film|1")).keySet shouldBe Set("poster|film|1")
    an[UnsupportedOperationException] should be thrownBy own.put(TmdbKind.Family, Seq("x" -> new BsonDocument()))
  }

  "the local store" should "read back what an earlier run filed, the later write of an id winning, and drop a torn last record" in {
    val dir = scratch()
    val one = new DiskTmdbDocuments(dir)
    one.put(TmdbKind.Family, Seq("imdb|title|lalka" -> new BsonDocument("n", new BsonString("1"))))
    one.put(TmdbKind.Family, Seq("imdb|title|lalka" -> new BsonDocument("n", new BsonString("2")), "rt|title|x" -> new BsonDocument()))
    Files.write(dir.resolve("identity_family_answers.log"), Array[Byte](0, 0, 0, 9, 'h'.toByte), java.nio.file.StandardOpenOption.APPEND)
    val two = new DiskTmdbDocuments(dir)
    two.size(TmdbKind.Family) shouldBe 2
    two.get(TmdbKind.Family, Seq("imdb|title|lalka"))("imdb|title|lalka").getString("n").getValue shouldBe "2"
  }

  "the memoised mirror" should "read each document once, a missing one too, and write through" in {
    val reads = new java.util.concurrent.atomic.AtomicInteger
    val inner = new InMemoryTmdbDocuments
    inner.put(TmdbKind.Family, Seq("a" -> new BsonDocument("n", new BsonString("1"))))
    val counted = new services.tmdb.TmdbDocuments {
      def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = { reads.incrementAndGet(); inner.get(kind, ids) }
      def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit = inner.put(kind, docs)
    }
    val memo = new WhatIfAnswers.Memoised(counted, () => ())
    memo.warm(TmdbKind.Family, Seq("a", "b"))
    memo.get(TmdbKind.Family, Seq("a", "b")).keySet shouldBe Set("a")
    memo.get(TmdbKind.Family, Seq("b")) shouldBe empty
    reads.get shouldBe 1
    memo.put(TmdbKind.Family, Seq("b" -> new BsonDocument()))
    thePoint {
      memo.get(TmdbKind.Family, Seq("b")).keySet shouldBe Set("b")
      inner.size(TmdbKind.Family) shouldBe 2
      reads.get shouldBe 1
    }
  }

  /** A store of `held` documents of every kind that logs each `get` and `answers` it is asked, with the ids. */
  private final class LoggedDocuments(held: Map[String, BsonDocument], log: scala.collection.mutable.ArrayBuffer[String], name: String)
      extends services.tmdb.TmdbDocuments {
    def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = { log += s"$name.get ${ids.mkString(",")}"; held.filter(d => ids.contains(d._1)) }
    override def answers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = {
      log += s"$name.answers ${ids.mkString(",")}"; held.filter(d => ids.contains(d._1))
    }
    def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit = log += s"$name.put ${docs.map(_._1).mkString(",")}"
  }
  private def tagged(tag: String) = new BsonDocument("from", new BsonString(tag))

  "the layered store" should "ask `over` first and `under` only for what `over` lacks, on every kind of read, and write to `under` alone" in {
    val log     = scala.collection.mutable.ArrayBuffer.empty[String]
    val layered = new WhatIfAnswers.Layered(new LoggedDocuments(Map("1" -> tagged("over")), log, "over"),
      new LoggedDocuments(Map("1" -> tagged("under"), "2" -> tagged("under")), log, "under"))
    def fromOf(read: Map[String, BsonDocument]) = read.map { case (id, d) => id -> d.getString("from").getValue }
    fromOf(layered.get(TmdbKind.Query, Seq("1", "2"))) shouldBe Map("1" -> "over", "2" -> "under")
    fromOf(layered.answers(TmdbKind.Query, Seq("1", "2"))) shouldBe Map("1" -> "over", "2" -> "under")
    fromOf(layered.answersReadThrough(TmdbKind.Query, Seq("1", "2"))) shouldBe Map("1" -> "over", "2" -> "under")
    layered.filmHits(Seq("1", "2")) shouldBe empty
    layered.put(TmdbKind.Query, Seq("3" -> tagged("new")))
    thePoint {
      log.toSeq shouldBe Seq("over.get 1,2", "under.get 2", "over.answers 1,2", "under.answers 2", "over.answers 1,2", "under.answers 2",
        "over.answers 1,2", "under.answers 2", "under.put 3")
    }
  }

  "the memoised mirror" should "serve every kind of read from what it holds, reading `inner` only for the ids it has not seen" in {
    val log   = scala.collection.mutable.ArrayBuffer.empty[String]
    val memo  = new WhatIfAnswers.Memoised(new LoggedDocuments(Map("1" -> tagged("inner")), log, "inner"), () => ())
    memo.get(TmdbKind.Query, Seq("1", "2")).keySet shouldBe Set("1")
    memo.answers(TmdbKind.Query, Seq("1", "2")).keySet shouldBe Set("1")
    memo.answersReadThrough(TmdbKind.Query, Seq("1", "2")).keySet shouldBe Set("1")
    memo.filmHits(Seq("1")) shouldBe empty
    memo.get(TmdbKind.Query, Seq("1", "3")).keySet shouldBe Set("1")
    log.toSeq shouldBe Seq("inner.get 1,2", "inner.get 1", "inner.get 3")
  }

  "a mirror read" should "be asked again when it times out, and the timeout thrown once it keeps timing out" in {
    val tries = new java.util.concurrent.atomic.AtomicInteger
    WhatIfAnswers.patient(() => (), times = 3) {
      if (tries.incrementAndGet() < 2) throw new java.util.concurrent.TimeoutException("Future timed out after [30 seconds]"); "read"
    } shouldBe "read"
    tries.set(0)
    thePoint {
      a[java.util.concurrent.TimeoutException] should be thrownBy
        WhatIfAnswers.patient[String](() => (), times = 2) { tries.incrementAndGet(); throw new java.util.concurrent.TimeoutException("again") }
      tries.get shouldBe 2
    }
  }

  "the throttle" should "halve a host's concurrency on a 429 and never ask it more at once than its limit" in {
    val refuse   = new java.util.concurrent.atomic.AtomicBoolean(true)
    val wire = new clients.tools.OverlapProbeFetch(url =>
      if (refuse.getAndSet(false)) throw new tools.HttpStatusException(429, "GET", url, None) else "{}")
    val throttled = new Throttled(wire, start = 4)
    scala.util.Try(throttled.get("https://api.example.org/first"))
    wire.resetOverlap()
    SpecPool.using(8) { pool =>
      (1 to 16).map(i => pool.submit(() => throttled.get(s"https://api.example.org/$i"))).foreach(_.get)
    }
    wire.mostInFlight shouldBe 2
    throttled.report() should include ("17 live request(s)")
    throttled.report() should include ("halved 1 time(s)")
  }

  "a failed live ask" should "be asked again after the breaker's cool-down on an open circuit or a connect timeout, and only then count as failed" in {
    import WhatIfAnswers.AskRetry
    val open    = new tools.CircuitOpenException("filmweb.pl", 30000)
    val connect = new java.net.http.HttpConnectTimeoutException("HTTP connect timed out")
    AskRetry.waitFor(open, left = 2) shouldBe Some(31000L)
    AskRetry.waitFor(new RuntimeException("wrapped", connect), left = 1) shouldBe Some(AskRetry.ConnectCoolDownMillis)
    AskRetry.waitFor(open, left = 0) shouldBe None                                            // retries spent: final
    AskRetry.waitFor(new tools.CircuitOpenException("h", 10 * 60 * 1000L), left = 2) shouldBe None // an outage, not a blip
    AskRetry.waitFor(new tools.HttpStatusException(500, "GET", "u", None), left = 2) shouldBe None
    AskRetry.waitFor(new java.net.ConnectException("refused"), left = 2) shouldBe None

    // a host skipped twice then answering: asked three times, counted as one ask and no failure
    val paused = new java.util.concurrent.CopyOnWriteArrayList[Long]
    val tries  = new java.util.concurrent.atomic.AtomicInteger
    val wire = new clients.tools.AnyMethodByUrlHttpFetch(_ => if (tries.incrementAndGet() <= 2) throw open else "{}")
    val throttled = new Throttled(wire, pause = paused.add(_))
    throttled.get("https://www.filmweb.pl/x") shouldBe "{}"
    paused.asScala.toSeq shouldBe Seq(31000L, 31000L)
    throttled.report() should include ("1 live request(s)")
    throttled.report() should include ("0 failed")
    throttled.report() should include ("2 asked again")

    // a host that stays skipped: the ask is failed, once, after its retries -- never passed silently
    tries.set(-100)
    thePoint {
      a[tools.CircuitOpenException] should be thrownBy throttled.get("https://www.filmweb.pl/y")
      throttled.report() should include ("2 live request(s)")
      throttled.report() should include ("1 failed")
    }
  }
}
