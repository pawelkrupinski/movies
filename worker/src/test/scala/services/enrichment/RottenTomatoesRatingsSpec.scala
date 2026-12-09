package services.enrichment


import services.movies.{CaffeineMovieCache, InMemoryMovieRepository}
import clients.HttpTmdbClient
import models.MovieRecord
import org.scalatest.flatspec.AnyFlatSpec
import clients.tools.{FailingHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.matchers.should.Matchers
import tools.{HttpFetch, UpstreamNotFound}
import services.movies.SingleCountryNormalizer.titleNormalizer

/**
 * Tests for `RottenTomatoesRatings` — the RT-score equivalent of `ImdbRatings`.
 * Covers per-row refresh and the full-corpus walk.
 *
 * Score-page HTML is the trimmed real-RT fixture we use for the client tests
 * (JSON-LD aggregateRating block). We inline a tiny variant per scenario to
 * keep each test self-contained.
 */
class RottenTomatoesRatingsSpec extends AnyFlatSpec with Matchers {

  // ── Test scaffolding ────────────────────────────────────────────────────────

  /** Build a movie-page HTML carrying the given Tomatometer percentage in the
   *  JSON-LD aggregateRating block — same shape the real RT page emits. */
  private def pageWithScore(score: Int): String =
    s"""<!doctype html><html><head>
       |<script type="application/ld+json">{"@type":"Movie","aggregateRating":{"@type":"AggregateRating","ratingValue":"$score"}}</script>
       |</head><body></body></html>""".stripMargin

  /** The same page, plus the `releaseYear` RT embeds in its `__NEXT_DATA__` —
   *  the field `parseReleaseYear` reads. */
  private def pageWithScoreAndYear(score: Int, year: Int): String =
    s"""<!doctype html><html><head>
       |<script type="application/ld+json">{"@type":"Movie","aggregateRating":{"@type":"AggregateRating","ratingValue":"$score"}}</script>
       |<script id="__NEXT_DATA__" type="application/json">{"releaseYear":"$year"}</script>
       |</head><body></body></html>""".stripMargin

  /** Stub HttpFetch that returns canned HTML keyed by URL. Throws for unknown
   *  URLs so a misrouted fetch surfaces loudly in tests. */
  private def httpStub(pages: Map[String, String]): HttpFetch = new ScriptedByUrlHttpFetch(url =>
      pages.getOrElse(url, UpstreamNotFound(url)))

  private def rtClient(pages: Map[String, String]): RottenTomatoesClient =
    new RottenTomatoesClient(http = httpStub(pages))

  private def mkEnrichment(rtUrl: Option[String], score: Option[Int] = None): MovieRecord =
    MovieRecord(
      imdbId            = Some("tt0001"),
      tmdbId            = Some(42),
      rottenTomatoes    = score,
      rottenTomatoesUrl = rtUrl
    )

  // ── refreshOneSync ──────────────────────────────────────────────────────────

  // The prod leak that outlived every other fix. `zaproszenie|1986` — Wanda
  // Jakubowska's war drama — carried rottentomatoes.com/m/the_invite, Olivia
  // Wilde's 2026 film. Re-resolution can't dislodge it: `resolveAndPersistUrl`
  // writes only on SUCCESS, and there is no RT page for the 1986 film to find,
  // so the wrong URL is scored again every tick, forever. The refresh already
  // fetches that page — reading the year it publishes costs nothing and is the
  // one moment we can tell the URL is not this film's.
  "a stored URL whose page names a different film's year" should "be dropped rather than scored" in {
    val url = "https://www.rottentomatoes.com/m/the_invite"
    val repository = new InMemoryMovieRepository(Seq(("Zaproszenie", Some(1986), mkEnrichment(Some(url), score = Some(96)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None),
      rtClient(Map(url -> pageWithScoreAndYear(96, 2026))))

    ratings.refreshOneSync(cache.keyOf("Zaproszenie", Some(1986)))

    val row = cache.get(cache.keyOf("Zaproszenie", Some(1986)))
    row.flatMap(_.rottenTomatoesUrl) shouldBe None
    withClue("the score belonged to the other film too: ")(row.flatMap(_.rottenTomatoes) shouldBe None)
  }

  it should "be kept when the page's year agrees with the film's" in {
    val url = "https://www.rottentomatoes.com/m/the_invite"
    val repository = new InMemoryMovieRepository(Seq(("Zaproszenie", Some(2026), mkEnrichment(Some(url), score = Some(50)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None),
      rtClient(Map(url -> pageWithScoreAndYear(96, 2026))))

    ratings.refreshOneSync(cache.keyOf("Zaproszenie", Some(2026)))

    val row = cache.get(cache.keyOf("Zaproszenie", Some(2026)))
    row.flatMap(_.rottenTomatoesUrl) shouldBe Some(url)
    row.flatMap(_.rottenTomatoes)    shouldBe Some(96)
  }

  it should "be kept when the page names no year at all — silence is not a contradiction" in {
    val url = "https://www.rottentomatoes.com/m/lalka_1969"
    val repository = new InMemoryMovieRepository(Seq(("Lalka", Some(1968), mkEnrichment(Some(url), score = Some(50)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None),
      rtClient(Map(url -> pageWithScore(83))))

    ratings.refreshOneSync(cache.keyOf("Lalka", Some(1968)))

    cache.get(cache.keyOf("Lalka", Some(1968))).flatMap(_.rottenTomatoesUrl) shouldBe Some(url)
  }

  "refreshOneSync" should "fetch the score and write it back when it differs from the cached value" in {
    val url = "https://www.rottentomatoes.com/m/the_dark_knight"
    val repository  = new InMemoryMovieRepository(Seq(("Dark Knight", Some(2008), mkEnrichment(Some(url), score = Some(50)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), rtClient(Map(url -> pageWithScore(94))))

    ratings.refreshOneSync(cache.keyOf("Dark Knight", Some(2008)))

    cache.get(cache.keyOf("Dark Knight", Some(2008))).flatMap(_.rottenTomatoes) shouldBe Some(94)
  }

  it should "not write back when the fetched score equals the cached value (idempotent)" in {
    val url = "https://www.rottentomatoes.com/m/the_dark_knight"
    val repository  = new InMemoryMovieRepository(Seq(("Dark Knight", Some(2008), mkEnrichment(Some(url), score = Some(94)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    repository.upserts.clear()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), rtClient(Map(url -> pageWithScore(94))))

    ratings.refreshOneSync(cache.keyOf("Dark Knight", Some(2008)))

    repository.upserts shouldBe empty
  }

  it should "report an RT read failure (network blip, 503, Cloudflare challenge) as a failure, keeping the score" in {
    val url = "https://www.rottentomatoes.com/m/foo"
    val repository  = new InMemoryMovieRepository(Seq(("Foo", Some(2024), mkEnrichment(Some(url), score = Some(50)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val failing = new RottenTomatoesClient(http = new ScriptedByUrlHttpFetch(u => throw new tools.HttpStatusException(503, "GET", u, None)))
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), failing)

    // Thrown, so RatingHandler books a failed attempt rather than a checked, unchanged refresh.
    a[RuntimeException] should be thrownBy ratings.refreshOneSync(cache.keyOf("Foo", Some(2024)))
    // Cached score is preserved on failure — better stale than wrong.
    cache.get(cache.keyOf("Foo", Some(2024))).flatMap(_.rottenTomatoes) shouldBe Some(50)
  }

  // The old version claimed the stub "never is" fetched. That was never true: a
  // row without a URL is precisely the row RottenTomatoesRatings tries to RESOLVE
  // one for, and the slug ladder did fetch — the blanket swallow turned the
  // tripwire into a silent None so the false premise read as green. Modelled
  // honestly: RT has no page for this film (every probe 404s), row left clean.
  it should "leave the row clean when RT has no page for the film" in {
    val repository  = new InMemoryMovieRepository(Seq(("Foo", Some(2024), mkEnrichment(None))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), new RottenTomatoesClient(http = new ScriptedByUrlHttpFetch(u => UpstreamNotFound(u))))

    noException should be thrownBy ratings.refreshOneSync(cache.keyOf("Foo", Some(2024)))
    cache.get(cache.keyOf("Foo", Some(2024))).flatMap(_.rottenTomatoesUrl) shouldBe None
    cache.get(cache.keyOf("Foo", Some(2024))).flatMap(_.rottenTomatoes)    shouldBe None
  }

  it should "be a no-op when the cache has no entry for the key" in {
    val cache   = new CaffeineMovieCache(new InMemoryMovieRepository(normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), new RottenTomatoesClient(http = new ScriptedByUrlHttpFetch(_ => throw new RuntimeException("should not be called"))))

    noException should be thrownBy ratings.refreshOneSync(cache.keyOf("Missing", None))
  }

  // ── single-fetch persistence (no confirmation deadband) ──────────────────────

  // The confirmation deadband is gone: any successfully-fetched score is written
  // on the FIRST fetch. Previously a film on the base cadence needed the same
  // value confirmed twice before it committed, and since the pending-confirmation
  // map was in-memory (reset on every worker restart) those films never committed
  // a score at all. This is the regression that fix.
  "refreshOneSync" should "persist a changed Tomatometer on the very first fetch (no confirmation gate)" in {
    val url        = "https://www.rottentomatoes.com/m/x"
    val repository = new InMemoryMovieRepository(Seq(("X", Some(2026), mkEnrichment(Some(url), score = Some(67)))), normalizer = titleNormalizer)
    val cache      = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings    = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None),
      rtClient(Map(url -> pageWithScore(66))))
    val key = cache.keyOf("X", Some(2026))

    val reported = ratings.refreshOneSync(key)                  // one fetch — 66

    reported shouldBe Some("66%")
    cache.get(key).flatMap(_.rottenTomatoes) shouldBe Some(66)  // written immediately
  }

  // ── refreshAll ──────────────────────────────────────────────────────────────

  "refreshAll" should "walk every cached row with an RT URL and update each score that changed" in {
    val urls = Map(
      "A" -> "https://www.rottentomatoes.com/m/a",
      "B" -> "https://www.rottentomatoes.com/m/b",
      "C" -> "https://www.rottentomatoes.com/m/c"
    )
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, mkEnrichment(Some(urls("A")), score = Some(50))),
      ("B", None, mkEnrichment(Some(urls("B")), score = Some(60))),
      ("C", None, mkEnrichment(Some(urls("C")), score = Some(70)))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), rtClient(Map(
      urls("A") -> pageWithScore(74),  // changed
      urls("B") -> pageWithScore(60),  // unchanged
      urls("C") -> pageWithScore(81)   // changed
    )))

    ratings.refreshAll()

    cache.get(cache.keyOf("A", None)).flatMap(_.rottenTomatoes) shouldBe Some(74)
    cache.get(cache.keyOf("B", None)).flatMap(_.rottenTomatoes) shouldBe Some(60)
    cache.get(cache.keyOf("C", None)).flatMap(_.rottenTomatoes) shouldBe Some(81)
  }

  it should "record each bulk-observed Tomatometer change into the adaptive cadence (and nothing for unchanged rows)" in {
    val urlA = "https://www.rottentomatoes.com/m/a"
    val urlB = "https://www.rottentomatoes.com/m/b"
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, MovieRecord(tmdbId = Some(201), rottenTomatoes = Some(50), rottenTomatoesUrl = Some(urlA))),
      ("B", None, MovieRecord(tmdbId = Some(202), rottenTomatoes = Some(60), rottenTomatoesUrl = Some(urlB)))
    ), normalizer = titleNormalizer)
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val cadence = new services.cadence.InMemoryRatingCadenceStore
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None),
      rtClient(Map(urlA -> pageWithScore(74), urlB -> pageWithScore(60))),  // A moves, B unchanged
      cadenceRecorder = (key, tmdbId, v) => cadence.record(services.tasks.RatingTasks.dedupKey(services.freshness.FreshnessKind.RtRating, key, tmdbId), v,
        java.time.Instant.parse("2026-06-01T10:00:00Z")))

    ratings.refreshAll()

    cadence.statsFor("rt|tmdb:201").flatMap(_.lastChange).map(_.to) shouldBe Some("74%")
    cadence.statsFor("rt|tmdb:202")                                    shouldBe None
  }

  it should "drop a stored URL whose page names a different film's year, exactly as the per-row refresh does" in {
    // The operator-triggered bulk walk read only the score off each stored URL,
    // never the year beside it — so the per-row guard's "Zaproszenie" (1986)
    // carrying Olivia Wilde's 2026 "The Invite" was re-scored by every bulk run.
    val url = "https://www.rottentomatoes.com/m/the_invite"
    val repository = new InMemoryMovieRepository(Seq(("Zaproszenie", Some(1986), mkEnrichment(Some(url), score = Some(50)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None),
      rtClient(Map(url -> pageWithScoreAndYear(96, 2026))))

    ratings.refreshAll()

    val row = cache.get(cache.keyOf("Zaproszenie", Some(1986)))
    row.flatMap(_.rottenTomatoesUrl) shouldBe None
    row.flatMap(_.rottenTomatoes) shouldBe None
  }

  it should "not count a wrong-film page as a score change, nor write a second time for it" in {
    // The drop is the one write a namesake's page earns. The walk used to read the rejected
    // page as a score that moved to "none" and write that too, counting it as changed.
    val url = "https://www.rottentomatoes.com/m/the_invite"
    val repository = new InMemoryMovieRepository(Seq(("Zaproszenie", Some(1986), mkEnrichment(Some(url), score = Some(50)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None),
      rtClient(Map(url -> pageWithScoreAndYear(96, 2026))))
    repository.upserts.clear()

    val result = ratings.refreshAll()

    result.changed shouldBe Some(0)
    repository.upserts.size shouldBe 1 // the drop, and nothing after it
  }

  it should "skip rows without an RT URL (no GET issued, no exception)" in {
    val urlA = "https://www.rottentomatoes.com/m/a"
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, mkEnrichment(Some(urlA))),
      // No RT URL — must not be fetched.
      ("B", None, mkEnrichment(None))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    // Stub only knows A; if the walk tries to fetch B-related anything, it throws.
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), rtClient(Map(urlA -> pageWithScore(85))))

    noException should be thrownBy ratings.refreshAll()
    cache.get(cache.keyOf("A", None)).flatMap(_.rottenTomatoes) shouldBe Some(85)
    cache.get(cache.keyOf("B", None)).flatMap(_.rottenTomatoes) shouldBe None
  }

  // ── hint-keyed url cache ─────────────────────────────────────────────────────

  // Two rows that share the RT hint key (same cleanTitle → same title/fallback,
  // year None via the apiKey-less TMDB) but stay DISTINCT cache rows — distinct
  // tmdbIds keep them as separate same-title "remakes" rather than collapsing.
  // Each fetch of /m/foo is counted; discovery probes it once, the score scrape
  // once. With the cache the SECOND row's probe is skipped (one fewer GET).
  private def twoFooRows() = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(
    ("Foo", Some(2024), MovieRecord(tmdbId = Some(42))),
    ("Foo", Some(2025), MovieRecord(tmdbId = Some(99)))
  ), normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
  private def countingRt(gets: java.util.concurrent.atomic.AtomicInteger): RottenTomatoesClient =
    new RottenTomatoesClient(http = new ScriptedByUrlHttpFetch(_ => { gets.incrementAndGet(); pageWithScore(80) }))

  "the RT url cache" should "probe the slug once across two rows sharing the hints" in {
    val gets = new java.util.concurrent.atomic.AtomicInteger(0)
    val cache = twoFooRows()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), countingRt(gets),
      new services.resolution.WriteThroughResolutionCache(new services.resolution.InMemoryResolutionStore(normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned)))

    ratings.refreshOneSync(cache.keyOf("Foo", Some(2024)))
    ratings.refreshOneSync(cache.keyOf("Foo", Some(2025)))
    // row1: probe + score = 2; row2: score only (probe cached) = 1.
    gets.get() shouldBe 3
  }

  it should "probe again for each row without the cache (control)" in {
    val gets = new java.util.concurrent.atomic.AtomicInteger(0)
    val cache = twoFooRows()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), countingRt(gets),
      services.resolution.ResolutionCache.passthrough)

    ratings.refreshOneSync(cache.keyOf("Foo", Some(2024)))
    ratings.refreshOneSync(cache.keyOf("Foo", Some(2025)))
    gets.get() shouldBe 4
  }

  // The operator's corpus-wide button exists to CORRECT bad data, but it used to
  // treat a stored URL as authoritative and only re-scrape the score off it — so
  // a row pointing at the wrong film could never be fixed, and the run reported
  // "0 changed". A row with a tmdbId now re-resolves even when it already has a
  // URL, and a better one replaces it.
  it should "re-resolve a row that ALREADY has a URL, instead of trusting it" in {
    val stored = "https://www.rottentomatoes.com/m/the_odyssey"
    val repository = new InMemoryMovieRepository(Seq(
      ("The Odyssey", Some(2026), MovieRecord(tmdbId = Some(1368337), rottenTomatoesUrl = Some(stored)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val asked = scala.collection.mutable.Set.empty[String]
    val client = new RottenTomatoesClient(http = new ScriptedByUrlHttpFetch(url => { asked += url; UpstreamNotFound(url) }))

    SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), client).refreshAll()

    // The de-articled slug probe proves the DISCOVERY path ran. Before the
    // re-partition this row was score-only: the sole request would have been to
    // the stored URL, and a wrong one could never be corrected.
    asked should contain("https://www.rottentomatoes.com/m/theodyssey")
    // The stored URL is still fetched — step 2 refreshes the score off whatever
    // URL the row ends up holding. Re-resolving must ADD a check, not replace one.
    asked should contain(stored)
  }

  // The fallback the re-partition must not break: a row with a URL but NO tmdbId
  // cannot re-resolve, so it keeps refreshing its score off the stored URL.
  it should "still refresh the score of a row that has a URL but no tmdbId" in {
    val url = "https://www.rottentomatoes.com/m/a"
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, MovieRecord(rottenTomatoes = Some(50), rottenTomatoesUrl = Some(url)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None),
      rtClient(Map(url -> pageWithScore(74))))

    ratings.refreshAll()

    cache.get(cache.keyOf("A", None)).flatMap(_.rottenTomatoes) shouldBe Some(74)
  }

  // RT's and Metacritic's URL step answered `Success(resolveAndPersistUrl(...))`, so a probe whose read FAILED (an
  // RT 503 propagates, tools.ReadOutcome) threw out of the row and out of the walk: BoundedParallel lost every other
  // row of the operator's corpus refresh, and the task reported nothing of the scores it had moved.
  "refreshAll" should "count a row whose URL re-derivation throws as failed and still refresh the rest" in {
    val url = "https://www.rottentomatoes.com/m/b"
    val repository = new InMemoryMovieRepository(Seq(
      ("Oczy Ghany", Some(2025), MovieRecord(tmdbId = Some(1))),
      ("B", Some(2025), MovieRecord(tmdbId = Some(2), rottenTomatoes = Some(50), rottenTomatoesUrl = Some(url)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val client = new RottenTomatoesClient(http = new ScriptedByUrlHttpFetch(asked =>
      if (asked == url) pageWithScore(74)
      else if (asked.contains("oczy")) throw new RuntimeException("RT answered 503")
      else UpstreamNotFound(asked)))
    val result = SiteRatingsOf.rottenTomatoes(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), client).refreshAll()
    cache.get(cache.keyOf("B", Some(2025))).flatMap(_.rottenTomatoes) shouldBe Some(74)
    result.failed shouldBe Some(1)
  }
}
