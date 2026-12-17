package tools

import clients.tools.ScriptedByMethodHttpFetch
import clients.tools.{ConstantHttpFetch, ScriptedWireHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/**
 * The convergence suite's enrichment cache. The behaviour that matters is not
 * "a second call is faster" but "a second call gets the SAME answer" — including
 * when the first answer was a failure, which is most of a country's corpus.
 */
class CachingEnrichmentFetchSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  /** A delegate that answers from a script and counts what it was asked, so a
   *  test can assert the live service was consulted exactly once. */
  private final class ScriptedHttpFetch(answers: Map[String, () => String], gets: java.util.concurrent.atomic.AtomicInteger = new java.util.concurrent.atomic.AtomicInteger, byteGets: java.util.concurrent.atomic.AtomicInteger = new java.util.concurrent.atomic.AtomicInteger)
      extends ScriptedByMethodHttpFetch(
        url => { gets.incrementAndGet(); answers.getOrElse(url, () => throw new NoSuchElementException(url))() },
        (url, body) => { gets.incrementAndGet(); answers.getOrElse(s"$url|$body", () => throw new NoSuchElementException(url))() }) {
    var bytes: Array[Byte] = Array.emptyByteArray
    def calls: Int = gets.get
    def byteCalls: Int = byteGets.get
    override def getBytes(url: String): Array[Byte] = { byteGets.incrementAndGet(); bytes }
  }

  private def cacheOver(delegate: HttpFetch, store: InMemoryEnrichmentCacheStore = new InMemoryEnrichmentCacheStore())
      : (CachingEnrichmentFetch, EnrichmentCache, InMemoryEnrichmentCacheStore) = {
    val cache = new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen)
    (new CachingEnrichmentFetch(cache, delegate), cache, store)
  }

  "the enrichment cache" should "ask the live service once and replay the body after" in {
    val delegate = new ScriptedHttpFetch(Map("https://api.themoviedb.org/3/search?q=dune" -> (() => """{"id":1}""")))
    val (fetch, cache, _) = cacheOver(delegate)

    thePoint {
      fetch.get("https://api.themoviedb.org/3/search?q=dune") shouldBe """{"id":1}"""
      fetch.get("https://api.themoviedb.org/3/search?q=dune") shouldBe """{"id":1}"""

      delegate.calls shouldBe 1
      cache.statistics.hits shouldBe 1
      cache.statistics.fills shouldBe 1
    }
  }

  it should "write every answer through to the store, so the next run starts warm" in {
    val delegate = new ScriptedHttpFetch(Map("https://example.test/a" -> (() => "body")))
    val (fetch, _, store) = cacheOver(delegate)

    fetch.get("https://example.test/a")

    thePoint {
      store.writes shouldBe 1
      store.loadAll() shouldBe Map(CachingEnrichmentFetch.keyOf("GET", "https://example.test/a") -> CachedResponse.Body("body"))
    }
  }

  it should "serve a preloaded entry without touching the live service at all" in {
    val delegate = new ScriptedHttpFetch(Map.empty)
    val store = new InMemoryEnrichmentCacheStore(
      Map(CachingEnrichmentFetch.keyOf("GET", "https://example.test/a") -> CachedResponse.Body("from last run")))
    val (fetch, cache, _) = cacheOver(delegate, store)

    thePoint {
      cache.preload() shouldBe 1
      fetch.get("https://example.test/a") shouldBe "from last run"
      delegate.calls shouldBe 0
    }
  }

  // The headline behaviour. A corpus is full of titles TMDB will never match, and
  // re-asking about every one of them on every pass is both the slow half of the
  // sweep and the half most likely to answer differently the second time.
  it should "remember a 404 and replay it as the same typed failure, without re-asking" in {
    val delegate = new ScriptedHttpFetch(Map(
      "https://api.themoviedb.org/3/search?q=nope" ->
        (() => throw new HttpStatusException(404, "GET", "https://api.themoviedb.org/3/search?q=nope", None))))
    val (fetch, _, _) = cacheOver(delegate)

    val live = the [HttpStatusException] thrownBy fetch.get("https://api.themoviedb.org/3/search?q=nope")
    live.code shouldBe 404

    val replayed = the [HttpStatusException] thrownBy fetch.get("https://api.themoviedb.org/3/search?q=nope")
    thePoint {
      replayed.code shouldBe 404
      replayed.url  shouldBe "https://api.themoviedb.org/3/search?q=nope"
      // A remembered 404 and a live one used to read identically in the log, which made
      // a fully-cached run indistinguishable from one re-fetching every miss.
      withClue("a replayed failure must say it was replayed: ") {
        replayed.getMessage should include ("remembered")
      }

      withClue("a remembered failure must not re-ask the live service: ") { delegate.calls shouldBe 1 }
    }
  }

  // Callers branch on the STATUS — a 404 is a permanent miss, a 5xx is worth a
  // retry — so a replay that flattened them would make pass 2 behave differently
  // from pass 1, which is the precise thing this cache exists to prevent.
  it should "preserve the status code it remembered, not just the fact of failure" in {
    val delegate = new ScriptedHttpFetch(Map(
      "https://example.test/busy" -> (() => throw new HttpStatusException(503, "GET", "https://example.test/busy", None))))
    val (fetch, _, _) = cacheOver(delegate)

    the [HttpStatusException] thrownBy fetch.get("https://example.test/busy")
    thePoint {
      the [HttpStatusException] thrownBy fetch.get("https://example.test/busy") should have (Symbol("code") (503))
      withClue("the 503 must have come from the cache, not a second live call: ") { delegate.calls shouldBe 1 }
    }
  }

  // Main convergence run 2912: the gap fill met OMDb's spent daily quota and remembered a 401 for every OMDb gap; the
  // hermetic suite replayed them into OMDbClient's 30-minute pause and Germany's rows sat out their ceilings.
  it should "not remember a refused key, bare or inside a fallback chain's failure: it says nothing about the URL" in {
    val omdb    = "https://www.omdbapi.com/?t=Sonoma&apikey=k"
    val wrapped = "https://www.omdbapi.com/?t=Manon&apikey=k"
    val delegate = new ScriptedHttpFetch(Map(
      omdb    -> (() => throw new HttpStatusException(401, "GET", omdb, None)),
      wrapped -> (() => throw new RuntimeException(s"All 2 backends failed for get $wrapped:\n" +
        s"  direct: HttpStatusException: HTTP 401 for GET $wrapped\n  proxy: IOException: WWW-Authenticate header missing"))))
    val (fetch, _, store) = cacheOver(delegate)

    thePoint {
      for (url <- Seq(omdb, wrapped, omdb, wrapped)) an [Exception] should be thrownBy fetch.get(url)

      withClue("each refusal must have been asked again, not replayed: ") { delegate.calls shouldBe 4 }
      store.writes shouldBe 0
    }
  }

  it should "read a refused key remembered before as a miss, and ask again" in {
    val (bare, wrapped) = ("https://www.omdbapi.com/?t=Sonoma&apikey=k", "https://www.omdbapi.com/?t=Manon&apikey=k")
    val store = new InMemoryEnrichmentCacheStore(Map(
      CachingEnrichmentFetch.keyOf("GET", bare)    -> CachedResponse.Failed(Some(401), "GET", s"HTTP 401 for GET $bare"),
      CachingEnrichmentFetch.keyOf("GET", wrapped) -> CachedResponse.Failed(None, "GET",
        s"java.lang.RuntimeException: All 2 backends failed for get $wrapped:\n  direct: HttpStatusException: HTTP 401 for GET $wrapped")))
    val delegate = new ScriptedHttpFetch(Map(bare -> (() => """{"Response":"True"}"""), wrapped -> (() => """{"Response":"True"}""")))
    // a hermetic replay's cache: the one that loads what a recording or fill wrote down of its transient failures
    val cache = new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen, persistSuccesses = false, transients = EnrichmentCache.Transients.Replayed)
    val fetch = new CachingEnrichmentFetch(cache, delegate)

    thePoint {
      cache.preload() shouldBe 2
      fetch.get(bare) shouldBe """{"Response":"True"}"""
      fetch.get(wrapped) shouldBe """{"Response":"True"}"""
      delegate.calls shouldBe 2
    }
  }

  it should "remember a network failure and replay it as a cache failure naming the original" in {
    val delegate = new ScriptedHttpFetch(Map(
      "https://example.test/dead" -> (() => throw new java.net.SocketTimeoutException("read timed out"))))
    val (fetch, _, _) = cacheOver(delegate)

    the [java.net.SocketTimeoutException] thrownBy fetch.get("https://example.test/dead")

    val replayed = the [CachedEnrichmentFailure] thrownBy fetch.get("https://example.test/dead")
    thePoint {
      replayed.getMessage should include ("SocketTimeoutException")
      replayed.getMessage should include ("read timed out")
      delegate.calls shouldBe 1
    }
  }

  // IMDb's rating query is one POST URL for every film, distinguished only by the
  // GraphQL body — keyed on the URL alone, the whole corpus would share one answer.
  it should "key a POST by its body, so two films don't share one answer" in {
    val delegate = new ScriptedHttpFetch(Map(
      "https://graphql.imdb.test|{\"id\":\"tt1\"}" -> (() => "rating one"),
      "https://graphql.imdb.test|{\"id\":\"tt2\"}" -> (() => "rating two")))
    val (fetch, _, _) = cacheOver(delegate)

    thePoint {
      fetch.post("https://graphql.imdb.test", """{"id":"tt1"}""", "application/json") shouldBe "rating one"
      fetch.post("https://graphql.imdb.test", """{"id":"tt2"}""", "application/json") shouldBe "rating two"
      fetch.post("https://graphql.imdb.test", """{"id":"tt1"}""", "application/json") shouldBe "rating one"

      delegate.calls shouldBe 2
    }
  }

  // The base `getBytes` default round-trips through a UTF-8 decode, which mojibakes
  // a legacy single-byte page; the cache holds base64 so the wire bytes survive.
  it should "round-trip raw bytes losslessly rather than through a UTF-8 decode" in {
    val delegate = new ScriptedHttpFetch(Map.empty)
    delegate.bytes = Array[Byte](0x7A, 0xBF.toByte, 0xE6.toByte, 0x00)
    val (fetch, _, _) = cacheOver(delegate)

    thePoint {
      fetch.getBytes("https://example.test/legacy") shouldBe delegate.bytes
      fetch.getBytes("https://example.test/legacy") shouldBe delegate.bytes
      delegate.byteCalls shouldBe 1
    }
  }

  it should "keep a body and its raw bytes on separate keys" in {
    val delegate = new ScriptedHttpFetch(Map("https://example.test/x" -> (() => "text")))
    delegate.bytes = Array[Byte](1, 2, 3)
    val (fetch, _, _) = cacheOver(delegate)

    thePoint {
      fetch.get("https://example.test/x") shouldBe "text"
      fetch.getBytes("https://example.test/x") shouldBe Array[Byte](1, 2, 3)
      delegate.calls shouldBe 1
      delegate.byteCalls shouldBe 1
    }
  }

  // TMDB and OMDb authenticate in the query string, and this cache is written to a
  // database that outlives the run.
  it should "never put a credential in the key it stores" in {
    val key = CachingEnrichmentFetch.keyOf("GET", "https://api.themoviedb.org/3/movie/1?api_key=deadbeefsecret&language=pl-PL")
    thePoint {
      key should not include "deadbeefsecret"
      key should include ("language=pl-PL")
    }
  }

  it should "still tell two differently-parameterised requests apart after masking" in {
    val one = CachingEnrichmentFetch.keyOf("GET", "https://api.themoviedb.org/3/search?api_key=k&query=dune&year=2021")
    val two = CachingEnrichmentFetch.keyOf("GET", "https://api.themoviedb.org/3/search?api_key=k&query=dune&year=1984")
    thePoint {
      one should not be two
    }
  }

  it should "count a failed fill separately, so a rate-limited run is visible" in {
    val delegate = new ScriptedHttpFetch(Map(
      "https://example.test/ok"  -> (() => "fine"),
      "https://example.test/429" -> (() => throw new HttpStatusException(429, "GET", "https://example.test/429", None))))
    val (fetch, cache, _) = cacheOver(delegate)

    fetch.get("https://example.test/ok")
    the [HttpStatusException] thrownBy fetch.get("https://example.test/429")

    thePoint {
      cache.statistics.fills shouldBe 2
      cache.statistics.failures shouldBe 1
    }
  }

  // Three concurrent passes all miss on the same key at the same instant. Letting
  // both through would put two calls on the wire, and two live answers that
  // disagree (a 429 for one, a 200 for the other) read as an order-dependent
  // divergence that has nothing to do with ordering.
  it should "put only one live call on the wire when several passes miss at once" in {
    val calls   = new java.util.concurrent.atomic.AtomicInteger(0)
    val cache   = new EnrichmentCache(new InMemoryEnrichmentCacheStore(), _root_.tools.SpecStopwatch.Frozen)
    lazy val threads: Seq[Thread] = (1 to 4).map(_ => DedicatedThreads.unstarted(() => {
      new CachingEnrichmentFetch(cache, slowDelegate).get("https://example.test/contended")
      ()
    }))
    // Hold the fill open until every other pass is parked behind it, so they are
    // certain to have queued (bounded: a cache that let them through never parks them).
    lazy val slowDelegate: HttpFetch = new ConstantHttpFetch("answer") {
      override def get(url: String): String = {
        calls.incrementAndGet()
        val others = threads.filterNot(_ eq Thread.currentThread())
        Eventually.poll(pollMs = 1)(others.forall(other =>
          Set(Thread.State.BLOCKED, Thread.State.WAITING, Thread.State.TIMED_WAITING).contains(other.getState)))
        super.get(url)
      }
    }

    threads.foreach(_.start())
    threads.foreach(_.join(SpecTimeouts.Io.toMillis))

    thePoint {
      calls.get() shouldBe 1
      cache.statistics.fills shouldBe 1
    }
  }

  // The order-independence test drives three concurrent passes, each with its own
  // wiring and so its own fetch. They must agree about what the live service said.
  it should "share one set of answers across the several fetches built over it" in {
    val delegate = new ScriptedHttpFetch(Map("https://example.test/shared" -> (() => "answer")))
    val cache = new EnrichmentCache(new InMemoryEnrichmentCacheStore(), _root_.tools.SpecStopwatch.Frozen)
    val passOne = new CachingEnrichmentFetch(cache, delegate)
    val passTwo = new CachingEnrichmentFetch(cache, delegate)

    thePoint {
      passOne.get("https://example.test/shared") shouldBe "answer"
      passTwo.get("https://example.test/shared") shouldBe "answer"

      delegate.calls shouldBe 1
    }
  }

  /** Answers anything, so a test about the STORE isn't limited by a script. */
  private def alwaysAnswering = new ConstantHttpFetch("answer")

  /** `round` keeps the URLs distinct between calls: a repeat of the same URL is an
   *  in-memory HIT and never reaches the store at all, so a second sweep over the
   *  same list would silently assert nothing. */
  private def fill(fetch: CachingEnrichmentFetch, count: Int, round: Int = 1): Unit =
    (1 to count).foreach(index => fetch.get(s"https://example.test/miss-$round-$index"))

  // The failure this exists to prevent, in full: CI pointed the cache at a tunnel
  // that was never started, so every write blocked for the driver's 5s server
  // selection and then failed. The writes are on the fetch path — `remember` holds
  // the key's single-flight lock — so a thousand misses cost well over an hour, and
  // all three convergence legs were cancelled at the 75-minute ceiling having done
  // nothing but wait. A store that cannot be reached has to stop being asked.
  it should "stop writing through to a store that keeps failing, rather than pay its timeout on every miss" in {
    val store = new UnreachableEnrichmentCacheStore
    val fetch = new CachingEnrichmentFetch(new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen), alwaysAnswering)

    thePoint {
      fill(fetch, 40)

      store.attempts shouldBe EnrichmentCache.MaxConsecutiveWriteFailures
    }
  }

  // Degrading to "no cache" is the whole allowance: the run costs live fills, never
  // correctness. It must not also start failing the fetches.
  it should "keep answering from memory while its store is unreachable" in {
    val delegate = new ScriptedHttpFetch(Map("https://example.test/a" -> (() => "body")))
    val fetch = new CachingEnrichmentFetch(new EnrichmentCache(new UnreachableEnrichmentCacheStore, _root_.tools.SpecStopwatch.Frozen), delegate)

    thePoint {
      fetch.get("https://example.test/a") shouldBe "body"
      fetch.get("https://example.test/a") shouldBe "body"

      withClue("an unwritable store must not cost the in-memory hit: ") { delegate.calls shouldBe 1 }
    }
  }

  // The tunnel these run over dies and RESTARTS, so tripping permanently would give
  // up a warm cache for the rest of a run over a fault that healed in seconds.
  it should "probe the store again once the suspension has elapsed" in {
    val store = new UnreachableEnrichmentCacheStore
    var now   = 0L
    val fetch = new CachingEnrichmentFetch(new EnrichmentCache(store, new Stopwatch(() => now)), alwaysAnswering)

    fill(fetch, 10)
    store.attempts shouldBe EnrichmentCache.MaxConsecutiveWriteFailures

    now += EnrichmentCache.WriteSuspension.toNanos + 1
    thePoint {
      fill(fetch, 10, round = 2)

      withClue("one probe after the cooldown, then suspended again: ") {
        store.attempts shouldBe EnrichmentCache.MaxConsecutiveWriteFailures + 1
      }
    }
  }

  // A 404 is a VERDICT about the URL: Rotten Tomatoes has no such slug, and it will
  // not have one tomorrow either. Worth keeping — it is the bulk of what makes a warm
  // run fast.
  it should "persist a 404, which is a verdict about the URL rather than the moment" in {
    val delegate = new ScriptedHttpFetch(Map(
      "https://www.rottentomatoes.com/m/nope" ->
        (() => throw new HttpStatusException(404, "GET", "https://www.rottentomatoes.com/m/nope", None))))
    val (fetch, _, store) = cacheOver(delegate)

    the [HttpStatusException] thrownBy fetch.get("https://www.rottentomatoes.com/m/nope")

    thePoint {
      store.writes shouldBe 1
    }
  }

  // A 429 / 503 / socket timeout says nothing about the URL — only about the moment.
  // Persisting one pins a rate-limit as though it were an answer, and every later run
  // replays "this film has no rating" without ever asking again. The corpus quietly
  // loses coverage and the suite still passes, because a remembered failure looks
  // exactly like a remembered verdict.
  private def transientCases: Seq[(String, () => Nothing)] = Seq(
    "rate limited"  -> (() => throw new HttpStatusException(429, "GET", "https://example.test/t", None)),
    "server error"  -> (() => throw new HttpStatusException(503, "GET", "https://example.test/t", None)),
    "blocked"       -> (() => throw new HttpStatusException(403, "GET", "https://example.test/t", None)),
    "timed out"     -> (() => throw new java.net.SocketTimeoutException("read timed out")))

  transientCases.foreach { case (label, boom) =>
    it should s"NOT persist a $label failure, so the next run retries it" in {
      val (fetch, _, store) = cacheOver(new ScriptedHttpFetch(Map("https://example.test/t" -> boom)))

      the [Exception] thrownBy fetch.get("https://example.test/t")

      thePoint {
        withClue(s"a '$label' failure must not become a remembered verdict: ") { store.writes shouldBe 0 }
        store.loadAll() shouldBe empty
      }
    }
  }

  // It must still be remembered for THIS run. Three concurrent passes share one cache,
  // and if a rate-limited URL were simply re-asked, one pass could get the 429 and
  // another the 200 — which the order-independence test would report as an
  // order-dependence that isn't one.
  it should "still replay a transient failure within the run it happened in" in {
    val delegate = new ScriptedHttpFetch(Map(
      "https://example.test/t" -> (() => throw new HttpStatusException(429, "GET", "https://example.test/t", None))))
    val (fetch, cache, _) = cacheOver(delegate)

    the [HttpStatusException] thrownBy fetch.get("https://example.test/t")
    the [HttpStatusException] thrownBy fetch.get("https://example.test/t")

    thePoint {
      withClue("a transient failure must not be re-asked mid-run: ") { delegate.calls shouldBe 1 }
      cache.statistics.transient shouldBe 1
    }
  }

  // An open breaker (or the fleet pacer) refusing a request is our own stack saying "come back
  // in openForMs" — nothing reached the host, so it is no answer to remember. Remembered, it
  // outlived its window by the whole run: Germany's recording (run 38251516862) had 10,123 IMDb
  // suggestion lookups refused in the one second the breaker opened, and replayed that refusal
  // 42,596 times over the next hour while the resolver's deferred retries came back for them —
  // 15,144 candidate queries unanswered and tmdbId 5.3% under production.
  it should "not remember an open circuit's refusal, so the deferred retry reaches the host" in {
    var refuse = true
    val delegate = new ScriptedHttpFetch(Map("https://v3.sg.media-imdb.com/suggestion/d/dune.json" -> (() =>
      if (refuse) throw new CircuitOpenException("v3.sg.media-imdb.com", 60000L, Some("HTTP 429")) else """{"d":[]}""")))
    val store = new InMemoryEnrichmentCacheStore()
    val fetch = new CachingEnrichmentFetch(
      new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen, persistSuccesses = false, transients = EnrichmentCache.Transients.Recorded), delegate)

    val refused = the [CircuitOpenException] thrownBy fetch.get("https://v3.sg.media-imdb.com/suggestion/d/dune.json")
    withClue("the caller must still see the refusal as one, so it defers by openForMs: ") { refused.openForMs shouldBe 60000L }
    withClue("a refusal is not a failure to write down for a hermetic replay: ") { store.loadAll() shouldBe empty }

    refuse = false
    thePoint {
      fetch.get("https://v3.sg.media-imdb.com/suggestion/d/dune.json") shouldBe """{"d":[]}"""
      delegate.calls shouldBe 2
    }
  }

  // Recordings made before that fix carry such refusals in their restored cache, for up to its
  // expiry: one written down is no answer either, so a recording asks again instead of replaying it.
  it should "ask again where an earlier recording wrote down an open circuit's refusal" in {
    val url = "https://v3.sg.media-imdb.com/suggestion/d/dune.json"
    val delegate = new ScriptedHttpFetch(Map(url -> (() => """{"d":[]}""")))
    val store = new InMemoryEnrichmentCacheStore()
    val cache = new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen, persistSuccesses = false, transients = EnrichmentCache.Transients.Recorded)
    cache.remember(CachingEnrichmentFetch.keyOf("GET", url), CachedResponse.failureOf(
      new CircuitOpenException("v3.sg.media-imdb.com", 60000L, Some("HTTP 429")), "GET"))

    thePoint {
      new CachingEnrichmentFetch(cache, delegate).get(url) shouldBe """{"d":[]}"""
      delegate.calls shouldBe 1
    }
  }

  /** A recording run over an empty store, its one page answering `answer`. */
  private def recordingOf(answer: () => String): (InMemoryEnrichmentCacheStore, CachingEnrichmentFetch) = {
    val store = new InMemoryEnrichmentCacheStore()
    (store, new CachingEnrichmentFetch(
      new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen, persistSuccesses = false, transients = EnrichmentCache.Transients.Recorded),
      new ScriptedHttpFetch(Map("https://example.test/t" -> answer))))
  }

  // A HERMETIC replay can only answer what the recording wrote down, and a transient
  // failure left unwritten is a request the replay has no answer for: measured on Poland's
  // and the UK's samples, every gap a hermetic replay of the published tree hit was one of
  // those (OMDb over quota, Cinemeta 504s, a Cineworld 403). So a RECORDING run writes them
  // down — and still asks them again next time, exactly as if it had not.
  transientCases.foreach { case (label, boom) =>
    it should s"write a $label failure down for a hermetic replay, but ask it again on the next recording" in {
      val (store, recording) = recordingOf(boom)
      the [Exception] thrownBy recording.get("https://example.test/t")
      withClue("recorded for the hermetic replay: ") { store.writes shouldBe 1 }

      val nextRecording = new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen, persistSuccesses = false, transients = EnrichmentCache.Transients.Recorded)
      withClue("the next recording must not preload it: ") { nextRecording.preload() shouldBe 0 }
      val delegate = new ScriptedHttpFetch(Map("https://example.test/t" -> (() => "answered")))
      thePoint {
        new CachingEnrichmentFetch(nextRecording, delegate).get("https://example.test/t") shouldBe "answered"
        delegate.calls shouldBe 1
      }
    }

    it should s"replay a recorded $label failure in a hermetic run without asking" in {
      val (store, recording) = recordingOf(boom)
      val original = the [Exception] thrownBy recording.get("https://example.test/t")

      val hermetic = new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen, persistSuccesses = false, transients = EnrichmentCache.Transients.Replayed)
      hermetic.preload() shouldBe 1
      val delegate = new ScriptedHttpFetch(Map.empty)
      val replayed = the [Exception] thrownBy new CachingEnrichmentFetch(hermetic, delegate).get("https://example.test/t")

      delegate.calls shouldBe 0
      original match {
        case status: HttpStatusException => replayed.asInstanceOf[HttpStatusException].code shouldBe status.code
        case other                       => replayed.getMessage should include(other.getClass.getName)
      }
    }
  }

  // A hermetic run's own refusals are transient too — and must never be written down, or
  // the next recording would inherit a tree polluted with "the network was switched off".
  it should "never write a failure down in a hermetic run" in {
    val store = new InMemoryEnrichmentCacheStore()
    val fetch = new CachingEnrichmentFetch(
      new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen, persistSuccesses = false, transients = EnrichmentCache.Transients.Replayed),
      new HermeticHttpLeaf(new MissingFixtures))

    thePoint {
      a [MissingFixtureException] should be thrownBy fetch.get("https://example.test/t")
      store.writes shouldBe 0
    }
  }

  // Where a recording fixture tree is on disk, every successful response is already
  // written there — `RecordingHttpFetch` covers get, getBytes and post, and `getAsync`
  // delegates to `get`. Keeping a second copy in the cache tripled a country's tarball
  // (the UK reached 434 MB) for something the fixtures are consulted for FIRST and the
  // cache is therefore never asked about. What only the cache can hold is the verdict a
  // response never arrived for.
  it should "leave successes to the fixture tree when one is recording them" in {
    val store = new InMemoryEnrichmentCacheStore()
    val cache = new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen, persistSuccesses = false)
    val delegate = new ScriptedHttpFetch(Map("https://example.test/a" -> (() => "body")))
    val fetch = new CachingEnrichmentFetch(cache, delegate)

    thePoint {
      fetch.get("https://example.test/a") shouldBe "body"

      withClue("the tree already holds this response: ") { store.writes shouldBe 0 }
      withClue("but the run must still answer from memory: ") {
        fetch.get("https://example.test/a") shouldBe "body"
        delegate.calls shouldBe 1
      }
    }
  }

  // The whole point of the cache in that arrangement. A 404 produces no response for
  // the recorder to write, so if this isn't persisted nothing is, and every run re-asks
  // every unresolved film's rating slugs.
  it should "still persist a 404 when successes are left to the tree" in {
    val store = new InMemoryEnrichmentCacheStore()
    val cache = new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen, persistSuccesses = false)
    val fetch = new CachingEnrichmentFetch(cache, new ScriptedHttpFetch(Map(
      "https://www.rottentomatoes.com/m/nope" ->
        (() => throw new HttpStatusException(404, "GET", "https://www.rottentomatoes.com/m/nope", None)))))

    the [HttpStatusException] thrownBy fetch.get("https://www.rottentomatoes.com/m/nope")

    thePoint {
      store.writes shouldBe 1
    }
  }

  it should "resume writing through once the store answers again" in {
    val store = new IntermittentEnrichmentCacheStore(failFirst = EnrichmentCache.MaxConsecutiveWriteFailures - 1)
    val fetch = new CachingEnrichmentFetch(new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen), alwaysAnswering)

    thePoint {
      fill(fetch, 10)

      withClue("a recovered store must be written to, not left tripped by old failures: ") {
        store.writes shouldBe 10 - (EnrichmentCache.MaxConsecutiveWriteFailures - 1)
      }
    }
  }

  // Convergence #2024/#2025: a recording files a Metacritic or Rotten Tomatoes page, and the 404 of every slug it
  // probed, under its BYTES key -- the recorder asks a header-less `getReply` (HttpRead's page read) through its
  // raw-byte `get`. A replay asking the same reply must reach those verdicts, not miss them under a GET key and stop
  // the slug ladder on a hermetic miss: Metascore and Tomatometer coverage fell ~85% in every country.
  "the recording chain" should "answer a header-less reply from the verdicts a recording filed under BYTES" in {
    val page  = "https://www.metacritic.com/movie/billy-elliot/"
    val gone  = "https://www.metacritic.com/movie/billy-elliot-2000/"
    val store = new InMemoryEnrichmentCacheStore(Map(
      CachingEnrichmentFetch.keyOf("BYTES", page) ->
        CachedResponse.ofBytes("<html>74</html>".getBytes("UTF-8")),
      CachingEnrichmentFetch.keyOf("BYTES", gone) -> CachedResponse.Failed(Some(404), "GET", s"HTTP 404 for $gone")))
    val cache = new EnrichmentCache(store, _root_.tools.SpecStopwatch.Frozen)
    cache.preload() shouldBe 2
    val tree  = tempDirectory("recorded-chain")
    val wire  = new ScriptedHttpFetch(Map.empty)
    val chain = ArchiveReplayWiring.recordedChain("tree", settings.FixtureRoot(tree), Some(cache), wire, "tree", "verdicts")

    thePoint {
      chain.getReply(page, Map.empty).body shouldBe "<html>74</html>"
      (the [HttpStatusException] thrownBy chain.getReply(gone, Map.empty)).code shouldBe 404
      (wire.calls, wire.byteCalls) shouldBe ((0, 0))
    }
  }

  private val typedReply = HttpReply("<html>moved</html>", Some("text/html; charset=utf-8"), finalUrl = Some("https://example.test/moved"))

  private def typedWire(urls: String*) =
    new ScriptedWireHttpFetch(urls.map(_ -> ScriptedWireHttpFetch.Replied(typedReply)).toMap)

  "a cached reply" should "keep its content type and final URL when replayed, for a header-less read and a header read" in {
    val page              = "https://example.test/page"
    val wire              = typedWire(page)
    val (fetch, _, store) = cacheOver(wire)

    thePoint {
      fetch.getReply(page, Map.empty) shouldBe typedReply
      fetch.getReply(page, Map.empty) shouldBe typedReply
      fetch.getReply(page, Map("x-h" -> "1")) shouldBe typedReply
      fetch.getReply(page, Map("x-h" -> "1")) shouldBe typedReply
      fetch.postReply(page, "q", "application/json") shouldBe typedReply
      fetch.postReply(page, "q", "application/json") shouldBe typedReply

      wire.requests shouldBe List(s"getReply $page", s"getReply $page", s"postReply $page")
      // The keys of the call shapes that existed are unchanged: a header-less reply is filed under BYTES (what a recording of
      // it has always been filed under), a header read under GET, a POST under its body.
      store.loadAll().keySet shouldBe Set(CachingEnrichmentFetch.keyOf("BYTES", page), CachingEnrichmentFetch.keyOf("GET", page),
        CachingEnrichmentFetch.keyOf("POST", page, Some("q")))
    }
  }

  // The 4-argument `post` was refused by the cache (`HttpFetch`'s default throws for any header). Its headers are part of the
  // request, so a POST with them is a request of its own: keyed apart from the header-less one, by the header NAMES only
  // (a value may be a credential, and the key is written to the store; a client's header set is constant, so names tell
  // the shapes apart as `get(url, headers)` already treats a GET).
  "a POST with headers" should "be cached under a key of its own, apart from the same POST without headers" in {
    val url               = "https://example.test/graphql"
    val wire              = typedWire(url)
    val (fetch, _, store) = cacheOver(wire)

    fetch.post(url, "q", "application/json", Map("X-Api-Key" -> "secret")) shouldBe typedReply.body
    fetch.post(url, "q", "application/json", Map("X-Api-Key" -> "secret")) shouldBe typedReply.body
    fetch.post(url, "q", "application/json", Map.empty) shouldBe typedReply.body

    wire.requests shouldBe List(s"post+headers $url", s"post $url")
    val keys = store.loadAll().keySet
    thePoint {
      keys shouldBe Set(CachingEnrichmentFetch.keyOf("POST", url, Some("q")), CachingEnrichmentFetch.keyOf("POST", url, Some("q"), Set("x-api-key")))
      withClue("a credential's value must never reach a key: ")(keys.exists(_.contains("secret")) shouldBe false)
    }
  }
}
