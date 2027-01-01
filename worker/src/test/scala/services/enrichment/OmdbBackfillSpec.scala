package services.enrichment

import clients.tools.ScriptedByUrlHttpFetch
import models.{ImdbId, MovieRecord, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{CaffeineMovieCache, InMemoryMovieRepository, HydratedMovieCache}

import java.net.URLDecoder
import java.time.{Clock, Instant, ZoneOffset}
import scala.concurrent.duration.*
import services.movies.SingleCountryNormalizer.titleNormalizer
import ratchets.testsupport.ThePoint.thePoint

/**
 * Tests for `OmdbBackfill` — the OMDb IMDb-id backfill. It fills a missing
 * `imdbId` (by title search), never a rating value, never a rating site's link
 * (`RottenTomatoesRatings` owns `rottenTomatoesUrl`), and never overrides an id a
 * canonical writer already supplied.
 *
 * OMDb HTTP is stubbed: a `?t=` request echoes the queried title back with a
 * canned imdbID (so the title-match guard passes); a `?i=` request would carry a
 * tomatoURL, which the backfill must not write.
 */
class OmdbBackfillSpec extends AnyFlatSpec with Matchers {

  private val RtUrl = "https://www.rottentomatoes.com/m/the_film"

  /** Echoes the `?t=` title back (guard passes) with a canned id; serves a
   *  tomatoURL for `?i=`, which must never reach the row. Key present so the calls fire. */
  private def omdbStub: OMDbClient = new OMDbClient(
    http = new clients.tools.ScriptedByUrlHttpFetch(url =>
      if url.contains("?t=") then {
        val t = URLDecoder.decode(url.split("[?&]").find(_.startsWith("t=")).map(_.drop(2)).getOrElse(""), "UTF-8")
        s"""{"Title":"$t","imdbID":"tt0133093","Response":"True"}"""
      } else if url.contains("?i=") then
        s"""{"tomatoURL":"$RtUrl","Response":"True"}"""
      else """{"Response":"False","Error":"Movie not found!"}"""),
    apiKey = Some(settings.OmdbApiKey("test-key"))
  )

  private def cacheWith(record: MovieRecord) =
    new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Film", Some(2024), record)), normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned, stringPool = new _root_.models.StringPool).bootHydrated()
  private def keyOf(cache: CaffeineMovieCache) = cache.keyOf("Film", Some(2024))

  // ── golden path: recover the IMDb id, and only that ───────────────────────────

  "refreshOneSync" should "leave a film TMDB has no record of to the identity resolver's fallback source" in {
    // Its IMDb id is the resolver's to give, on every fact it publishes (`ResolverDecision.fallback`): a title
    // search guessed PL "Lalka" (2026) the 1968 film's.
    val cache = cacheWith(MovieRecord(tmdbAttempt = Some(models.TmdbAttempt.Legacy)))
    ImdbSourcesOf.backfill(cache, omdbStub, clock = _root_.tools.SpecClock.Pinned).refreshOneSync(keyOf(cache))
    cache.get(keyOf(cache)).flatMap(_.imdbId) shouldBe None
  }

  /** `row` as it is once the backfill asked OMDb about it. */
  private def backfilled(row: MovieRecord): MovieRecord = {
    val cache = cacheWith(row)
    ImdbSourcesOf.backfill(cache, omdbStub, clock = _root_.tools.SpecClock.Pinned).refreshOneSync(keyOf(cache))
    cache.get(keyOf(cache)).get
  }

  it should "recover a missing imdbId by title and write no Rotten Tomatoes link" in {
    val e = backfilled(MovieRecord(tmdbId = Some(TmdbId(603))))
    e.imdbId            shouldBe Some(ImdbId("tt0133093"))
    // The RT link is RottenTomatoesRatings' to find and verify: a second writer raced it.
    e.rottenTomatoesUrl shouldBe None
    // Nor any rating value — those stay for the canonical writers.
    e.imdbRating     shouldBe None
    e.rottenTomatoes shouldBe None
  }

  // ── never override an existing identifier ─────────────────────────────────────

  it should "make no OMDb call for a row that already has its imdbId, whatever its RT link" in {
    val cache = cacheWith(MovieRecord(imdbId = Some(ImdbId("tt7654321"))))  // canonical id, no RT link
    val backfill = ImdbSourcesOf.backfill(cache, new OMDbClient(
      http = new ScriptedByUrlHttpFetch(_ => throw new RuntimeException("imdbId present — no call")),
      apiKey = Some(settings.OmdbApiKey("test-key"))
    ), clock = _root_.tools.SpecClock.Pinned)
    noException should be thrownBy backfill.refreshOneSync(keyOf(cache))

    val e = cache.get(keyOf(cache)).get
    thePoint {
      e.imdbId            shouldBe Some(ImdbId("tt7654321"))
      e.rottenTomatoesUrl shouldBe None
    }
  }

  it should "recover imdbId via title search when only the rottenTomatoesUrl is already set" in {
    val e = backfilled(MovieRecord(tmdbId = Some(TmdbId(603)), rottenTomatoesUrl = Some("https://www.rottentomatoes.com/m/existing")))
    e.imdbId            shouldBe Some(ImdbId("tt0133093"))                                  // recovered
    e.rottenTomatoesUrl shouldBe Some("https://www.rottentomatoes.com/m/existing")  // untouched
  }

  it should "make NO write when OMDb cannot supply the imdbId" in {
    val repository = new InMemoryMovieRepository(Seq(("Film", Some(2024), MovieRecord(tmdbId = Some(TmdbId(603))))), normalizer = titleNormalizer)
    val cache = HydratedMovieCache.over(repository)
    repository.upserts.clear()
    // ?t= returns no match → nothing to write.
    val omdb = new OMDbClient(
      http = new ScriptedByUrlHttpFetch(_ => """{"Response":"False","Error":"Movie not found!"}"""),
      apiKey = Some(settings.OmdbApiKey("test-key"))
    )
    ImdbSourcesOf.backfill(cache, omdb, clock = _root_.tools.SpecClock.Pinned).refreshOneSync(keyOf(cache))
    repository.upserts shouldBe empty
  }

  // ── eligibility / gating ─────────────────────────────────────────────────────

  it should "be a no-op (no HTTP) when the row already has both imdbId and rottenTomatoesUrl" in {
    val cache = cacheWith(MovieRecord(imdbId = Some(ImdbId("tt0133093")), rottenTomatoesUrl = Some("https://www.rottentomatoes.com/m/existing")))
    val backfill = ImdbSourcesOf.backfill(cache, new OMDbClient(
      http = new ScriptedByUrlHttpFetch(_ => throw new RuntimeException("nothing missing — no call")),
      apiKey = Some(settings.OmdbApiKey("test-key"))
    ), clock = _root_.tools.SpecClock.Pinned)
    noException should be thrownBy backfill.refreshOneSync(keyOf(cache))
  }

  it should "be a no-op when the OMDb key is unset (feature off — no HTTP call)" in {
    val cache = cacheWith(MovieRecord(tmdbId = Some(TmdbId(603))))
    val keyless = new OMDbClient(
      http = new ScriptedByUrlHttpFetch(_ => throw new RuntimeException("feature off — no call")),
      apiKey = None
    )
    ImdbSourcesOf.backfill(cache, keyless, clock = _root_.tools.SpecClock.Pinned).refreshOneSync(keyOf(cache))

    val e = cache.get(keyOf(cache)).get
    e.imdbId shouldBe None
    e.rottenTomatoesUrl shouldBe None
  }

  it should "record no miss when OMDb cannot be read, so the next sweep asks again" in {
    val cache    = cacheWith(MovieRecord(tmdbId = Some(TmdbId(603))))
    val attempts = new InMemoryOmdbAttemptStore
    val failing  = new OMDbClient(
      http = new ScriptedByUrlHttpFetch(url => throw new tools.HttpStatusException(401, "GET", url, None)),
      apiKey = Some(settings.OmdbApiKey("test-key"))
    )
    val result = ImdbSourcesOf.backfill(cache, failing, attempts, clock = _root_.tools.SpecClock.Pinned).refreshAll()
    result.failed shouldBe Some(1)
    attempts.all() shouldBe empty
    cache.get(keyOf(cache)).get.imdbId shouldBe None
  }

  it should "propagate an OMDb failure to the task (its retry sees it) and leave the row untouched" in {
    val cache = cacheWith(MovieRecord(tmdbId = Some(TmdbId(603))))
    val failing = new OMDbClient(
      http = new ScriptedByUrlHttpFetch(url => throw new tools.HttpStatusException(503, "GET", url, None)),
      apiKey = Some(settings.OmdbApiKey("test-key"))
    )
    a[tools.HttpStatusException] should be thrownBy ImdbSourcesOf.backfill(cache, failing, clock = _root_.tools.SpecClock.Pinned).refreshOneSync(keyOf(cache))
    cache.get(keyOf(cache)).get.imdbId shouldBe None
  }

  // ── full-corpus walk ─────────────────────────────────────────────────────────

  "refreshAll" should "recover the imdbId for every row missing one and leave every RT link alone" in {
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, MovieRecord(tmdbId = Some(TmdbId(603)))),                                                          // imdbId missing
      ("B", None, MovieRecord(imdbId = Some(ImdbId("tt0002")))),                                   // has its id → skip
      ("C", None, MovieRecord(imdbId = Some(ImdbId("tt0003")), rottenTomatoesUrl = Some(RtUrl)))   // fully identified → skip
    ), normalizer = titleNormalizer)
    val cache = HydratedMovieCache.over(repository)
    ImdbSourcesOf.backfill(cache, omdbStub, clock = _root_.tools.SpecClock.Pinned).refreshAll()

    cache.get(cache.keyOf("A", None)).get.imdbId            shouldBe Some(ImdbId("tt0133093")) // recovered
    cache.get(cache.keyOf("A", None)).get.rottenTomatoesUrl shouldBe None
    cache.get(cache.keyOf("B", None)).get.imdbId            shouldBe Some(ImdbId("tt0002"))    // untouched
    cache.get(cache.keyOf("B", None)).get.rottenTomatoesUrl shouldBe None              // not OMDb's to write
    cache.get(cache.keyOf("C", None)).get.rottenTomatoesUrl shouldBe Some(RtUrl)       // unchanged
  }

  it should "read the backoff store ONCE for the whole sweep, not a blocking read per candidate row" in {
    // The credit-drain bug: refreshAll did a per-row Mongo `get` (inBackoff) for
    // every row missing an id, corpus-wide, every sweep. It must now do ONE
    // batched `all()` read instead.
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, MovieRecord(tmdbId = Some(TmdbId(603)))),                                  // imdbId missing
      ("B", None, MovieRecord(tmdbId = Some(TmdbId(603)))),                                  // imdbId missing
      ("C", None, MovieRecord(tmdbId = Some(TmdbId(603)))),                                  // imdbId missing
      ("D", None, MovieRecord(imdbId = Some(ImdbId("tt9"))))               // has its id
    ), normalizer = titleNormalizer)
    val cache    = HydratedMovieCache.over(repository)
    val attempts = new CountingOmdbAttemptStore
    ImdbSourcesOf.backfill(cache, omdbStub, attempts, clock = _root_.tools.SpecClock.Pinned).refreshAll()

    attempts.allCalls shouldBe 1 // one batched read for the whole sweep
    attempts.getCalls shouldBe 0 // never a per-row blocking read (the drain)
  }

  it should "read the clock once for the whole sweep, and record every miss at that one instant" in {
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, MovieRecord(tmdbId = Some(TmdbId(1)))),
      ("B", None, MovieRecord(tmdbId = Some(TmdbId(2)))),
      ("C", None, MovieRecord(tmdbId = Some(TmdbId(3))))
    ), normalizer = titleNormalizer)
    val cache    = HydratedMovieCache.over(repository)
    val attempts = new InMemoryOmdbAttemptStore
    val sweepClock = new tools.MutableClock(Instant.parse("2026-12-02T10:00:00Z")).movingEachReadBy(java.time.Duration.ofMinutes(7))
    val noMatch = new OMDbClient(
      http = new ScriptedByUrlHttpFetch(_ => """{"Response":"False","Error":"Movie not found!"}"""),
      apiKey = Some(settings.OmdbApiKey("test-key"))
    )
    ImdbSourcesOf.backfill(cache, noMatch, attempts, clock = sweepClock).refreshAll()

    sweepClock.readCount shouldBe 1
    attempts.all().values.map(_.at).toSet shouldBe Set(Instant.parse("2026-12-02T10:00:00Z")) // all three, one instant
    attempts.all().size shouldBe 3
  }

  /** Counts reads so a per-row `get` regression in the sweep is caught. */
  private class CountingOmdbAttemptStore extends OmdbAttemptStore {
    var getCalls = 0
    var allCalls = 0
    private val inner = new InMemoryOmdbAttemptStore
    def get(filmKey: String): Option[OmdbAttempt] = { getCalls += 1; inner.get(filmKey) }
    def all(): Map[String, OmdbAttempt] = { allCalls += 1; inner.all() }
    def record(filmKey: String, level: Int, at: Instant): Unit = inner.record(filmKey, level, at)
  }

  // ── backoff ──────────────────────────────────────────────────────────────────

  private val T0 = Instant.parse("2026-06-01T00:00:00Z")
  // The film key OmdbBackfill stores under — derived the same way (cleanTitle|year).
  private def filmKey(cache: CaffeineMovieCache): String = {
    val k = keyOf(cache); s"${k.cleanTitle}|${k.year.map(_.toString).getOrElse("")}"
  }

  "backoff" should "skip a film still within its backoff window — no HTTP call" in {
    val cache = cacheWith(MovieRecord(tmdbId = Some(TmdbId(603))))
    val attempts = new InMemoryOmdbAttemptStore
    attempts.record(filmKey(cache), 1, T0) // missed at T0, level 1 → 2-day window
    var httpCalls = 0
    val omdb = new OMDbClient(new ScriptedByUrlHttpFetch(_ => { httpCalls += 1; """{"Response":"False","Error":"Movie not found!"}""" }), apiKey = Some(settings.OmdbApiKey("k")))
    val clock = Clock.fixed(T0.plusMillis(1.hour.toMillis), ZoneOffset.UTC) // 1h later — inside the 2d window

    ImdbSourcesOf.backfill(cache, omdb, attempts, clock).refreshOneSync(keyOf(cache))
    httpCalls shouldBe 0
    cache.get(keyOf(cache)).get.imdbId shouldBe None
  }

  it should "record a miss (level 1) when OMDb resolves nothing" in {
    val cache = cacheWith(MovieRecord(tmdbId = Some(TmdbId(603))))
    val attempts = new InMemoryOmdbAttemptStore
    val omdb = new OMDbClient(new ScriptedByUrlHttpFetch(_ => """{"Response":"False","Error":"Movie not found!"}"""), apiKey = Some(settings.OmdbApiKey("k")))

    ImdbSourcesOf.backfill(cache, omdb, attempts, Clock.fixed(T0, ZoneOffset.UTC)).refreshOneSync(keyOf(cache))
    attempts.get(filmKey(cache)).map(_.level) shouldBe Some(1)
  }

  it should "re-probe once the backoff window has elapsed" in {
    val cache = cacheWith(MovieRecord(tmdbId = Some(TmdbId(603))))
    val attempts = new InMemoryOmdbAttemptStore
    attempts.record(filmKey(cache), 1, T0) // 2-day window from T0
    val clock = Clock.fixed(T0.plusMillis(3.days.toMillis), ZoneOffset.UTC) // past the window

    ImdbSourcesOf.backfill(cache, omdbStub, attempts, clock).refreshOneSync(keyOf(cache))
    cache.get(keyOf(cache)).get.imdbId shouldBe Some(ImdbId("tt0133093")) // re-probed + recovered
  }

  "OmdbBackoff.window" should "double per consecutive miss and cap at 30 days" in {
    OmdbBackoff.window(0) shouldBe Duration.Zero
    OmdbBackoff.window(1) shouldBe 2.days
    OmdbBackoff.window(2) shouldBe 4.days
    OmdbBackoff.window(4) shouldBe 16.days
    OmdbBackoff.window(5) shouldBe 30.days // 32d capped
    OmdbBackoff.window(9) shouldBe 30.days
  }

  // ── the fleet's OMDb budget ───────────────────────────────────────────────────

  "a sweep the OMDb budget runs out on" should "stop asking, fail nothing, back nothing off, and leave the rest for later" in {
    val repository = new InMemoryMovieRepository(
      (1 to 5).map(i => (s"F$i", None, MovieRecord(tmdbId = Some(TmdbId(600 + i))))), normalizer = titleNormalizer)
    val cache    = HydratedMovieCache.over(repository)
    val attempts = new InMemoryOmdbAttemptStore
    val asked    = new java.util.concurrent.atomic.AtomicInteger(0)
    // Two permits for a sweep at this hour: 0.6 of a 1000/day budget is 600 a day, and the pinned clock is at 00:00 UTC,
    // 19 h into OMDb's day -- so a 3-permit limit gives bulk floor(3 * 0.6 * 19/24) = 1. One request, then none.
    val budget = new InMemoryOmdbBudget(limit = 3)
    val omdb = new OMDbClient(
      http = new ScriptedByUrlHttpFetch(_ => { asked.incrementAndGet(); """{"Response":"False","Error":"Movie not found!"}""" }),
      apiKey = Some(settings.OmdbApiKey("test-key")), budget = budget)
    val result = ImdbSourcesOf.backfill(cache, omdb, attempts, clock = _root_.tools.SpecClock.Pinned).refreshAll()
    asked.get shouldBe 1
    result.failed shouldBe Some(0)
    attempts.all() should have size 1 // the one film OMDb answered "not found" for; the rest untouched
  }

  // The walk is eight wide, so the first eight rows all START before any answer is in. A row past the eighth starts only once
  // a worker has finished -- and with no bulk permit every finished row recorded the spent budget first -- so at least one
  // row is deferred without being asked, whatever the scheduler does. (Five rows, as above, left that branch to the timing.)
  "a sweep longer than the walk is wide, with no bulk permit" should "defer the rows that start after the budget was seen spent" in {
    val repository = new InMemoryMovieRepository(
      (1 to 20).map(i => (s"F$i", None, MovieRecord(tmdbId = Some(TmdbId(600 + i))))), normalizer = titleNormalizer)
    val cache = HydratedMovieCache.over(repository)
    val asked = new java.util.concurrent.atomic.AtomicInteger(0)
    val omdb = new OMDbClient(
      http = new ScriptedByUrlHttpFetch(_ => { asked.incrementAndGet(); """{"Response":"False","Error":"Movie not found!"}""" }),
      apiKey = Some(settings.OmdbApiKey("test-key")), budget = new InMemoryOmdbBudget(limit = 1)) // bulk = floor(1 * 0.6 * 19/24) = 0
    val result = ImdbSourcesOf.backfill(cache, omdb, clock = _root_.tools.SpecClock.Pinned).refreshAll()
    asked.get shouldBe 0
    result.failed shouldBe Some(0)
    result.message should fullyMatch regex """.* ([1-9]\d*) left for a later sweep \(OMDb budget\)\."""
  }
}
