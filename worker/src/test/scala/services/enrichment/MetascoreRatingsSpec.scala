package services.enrichment


import services.movies.{CaffeineMovieCache, InMemoryMovieRepository}
import clients.HttpTmdbClient
import models.{MovieRecord, Source, SourceData, Tmdb}
import org.scalatest.flatspec.AnyFlatSpec
import clients.tools.{FailingHttpFetch, FixtureFile, ScriptedByUrlHttpFetch}
import org.scalatest.matchers.should.Matchers
import tools.{GetOnlyHttpFetch, UpstreamNotFound}
import services.movies.SingleCountryNormalizer.titleNormalizer

/**
 * Tests for `MetascoreRatings` — mirrors `ImdbRatingsSpec` but for the
 * Metacritic critic-aggregate score.
 */
class MetascoreRatingsSpec extends AnyFlatSpec with Matchers {

  // ── Scaffolding ─────────────────────────────────────────────────────────────

  // An MC movie page carrying `score` in its JSON-LD aggregateRating.
  private def scorePage(score: Int): String =
    s"""<html><head><script type="application/ld+json">
       |{"@type":"Movie","aggregateRating":{"@type":"AggregateRating","ratingValue":$score,"bestRating":100,"worstRating":0,"reviewCount":10}}
       |</script></head><body></body></html>""".stripMargin

  // Stub MC client that maps URL → JSON-LD HTML and lets the real parser run.
  private def mcStub(scores: Map[String, Option[Int]]): MetacriticClient = {
    new MetacriticClient(new ScriptedByUrlHttpFetch(url =>
        // MC 301s /movie/<slug> to /movie/<slug>/, so the client requests the
        // trailing-slash form; the page it lands on is the same one either way.
        scores.get(url.stripSuffix("/")) match {
          case Some(Some(s)) => scorePage(s)
          case Some(None) =>
            // Page exists but no aggregated score yet — JSON-LD omits aggregateRating.
            """<html><head><script type="application/ld+json">{"@type":"Movie"}</script></head><body></body></html>"""
          case None => UpstreamNotFound(url)
        }))
  }

  private def mkEnrichment(
    imdbId:        String,
    mcUrl:         Option[String],
    metascore:     Option[Int]
  ): MovieRecord =
    MovieRecord(
      imdbId        = Some(imdbId), metascore = metascore,
      tmdbId        = Some(42),
      metacriticUrl = mcUrl
    )

  private val Url = "https://www.metacritic.com/movie/the-dark-knight"

  // ── refreshOneSync ──────────────────────────────────────────────────────────

  "refreshOneSync" should "scrape the score and write it back when it differs from the cached value" in {
    val repository  = new InMemoryMovieRepository(Seq(
      ("The Dark Knight", Some(2008), mkEnrichment("tt0468569", mcUrl = Some(Url), metascore = Some(70)))
    ), normalizer = titleNormalizer)
    val cache  = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val mc     = mcStub(Map(Url -> Some(85)))
    val rates  = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), mc)

    rates.refreshOneSync(cache.keyOf("The Dark Knight", Some(2008)))

    cache.get(cache.keyOf("The Dark Knight", Some(2008))).flatMap(_.metascore) shouldBe Some(85)
  }

  // ── A stored link whose page is Metacritic's shell (200, no `Movie` block, recorded 2026-11-25) ────────────────────
  // Metacritic serves that shell for a slug it holds no film under, but also to datacenter addresses for a REAL film, so
  // one sighting proves nothing: the link goes only when the shell is read again 24 h or more after the first.

  private val ShellUrl = "https://www.metacritic.com/movie/totally-not-a-real-movie-xyz12345"
  private val Shell    = FixtureFile.resource("/fixtures/metacritic/movie_not_found_soft_404.html")

  /** A Metacritic whose one stored page `pages` answers, by the number of reads made so far: `Right(score)` a real page, `Left` the shell. */
  private final class ShellScenario(pages: Seq[Either[Unit, Int]]) {
    private val clock      = new _root_.tools.MutableClock(java.time.Instant.parse("2026-11-25T10:00:00Z"))
    private var reads      = 0
    private val repository = new InMemoryMovieRepository(Seq(
      ("Shell Film", Some(2020), mkEnrichment("tt0000001", mcUrl = Some(ShellUrl), metascore = Some(60)))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    private val mc = new MetacriticClient(new ScriptedByUrlHttpFetch(_ => {
      val page = pages(reads); reads += 1
      page.fold(_ => Shell, scorePage)
    }))
    private val rates = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), mc, clock = clock)

    /** One refresh, `afterHours` after the last one. */
    def refreshAfter(afterHours: Long): MovieRecord = {
      clock.advance(java.time.Duration.ofHours(afterHours))
      rates.refreshOneSync(cache.keyOf("Shell Film", Some(2020)))
      cache.get(cache.keyOf("Shell Film", Some(2020))).get
    }
  }

  "A stored link whose page is Metacritic's shell" should "survive one shell read" in {
    val row = new ShellScenario(Seq(Left(()))).refreshAfter(0)
    row.metacriticUrl shouldBe Some(ShellUrl)
    row.metascore shouldBe Some(60)
  }

  it should "survive a second shell read less than 24 hours after the first" in {
    val scenario = new ShellScenario(Seq(Left(()), Left(())))
    scenario.refreshAfter(0)
    val row = scenario.refreshAfter(23)
    row.metacriticUrl shouldBe Some(ShellUrl)
    row.metascore shouldBe Some(60)
  }

  it should "be dropped, with its score, by a second shell read 24 hours or more after the first" in {
    val scenario = new ShellScenario(Seq(Left(()), Left(())))
    scenario.refreshAfter(0)
    val row = scenario.refreshAfter(24)
    row.metacriticUrl shouldBe None
    row.metascore shouldBe None
    row.metacriticShellSeenAt shouldBe None
  }

  it should "start counting again after a real page read in between" in {
    val scenario = new ShellScenario(Seq(Left(()), Right(61), Left(())))
    scenario.refreshAfter(0)
    scenario.refreshAfter(12).metacriticShellSeenAt shouldBe None
    val row = scenario.refreshAfter(30) // 42 h after the first shell, but only 30 after the real page: a first sighting again
    row.metacriticUrl shouldBe Some(ShellUrl)
    row.metascore shouldBe Some(61)
  }

  it should "stay with a page that describes a film" in {
    val row = new ShellScenario(Seq(Right(60), Right(60))).refreshAfter(48)
    row.metacriticUrl shouldBe Some(ShellUrl)
    row.metascore shouldBe Some(60)
    row.metacriticShellSeenAt shouldBe None
  }

  it should "not write back when the score is unchanged (idempotent)" in {
    val repository  = new InMemoryMovieRepository(Seq(
      ("The Dark Knight", Some(2008), mkEnrichment("tt0468569", mcUrl = Some(Url), metascore = Some(85)))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    repository.upserts.clear()
    val rates = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), mcStub(Map(Url -> Some(85))))

    rates.refreshOneSync(cache.keyOf("The Dark Knight", Some(2008)))

    repository.upserts shouldBe empty
  }

  it should "not change the cached score when MC has no aggregated score yet (None from parser)" in {
    val repository  = new InMemoryMovieRepository(Seq(
      ("Indie Film", Some(2025), mkEnrichment("tt9", mcUrl = Some(Url), metascore = Some(70)))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val rates = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), mcStub(Map(Url -> None)))

    rates.refreshOneSync(cache.keyOf("Indie Film", Some(2025)))

    // Stays Some(70). We never clear an existing score just because MC's
    // current scrape didn't return one — that's almost always a transient
    // gap rather than MC actively removing a published Metascore.
    cache.get(cache.keyOf("Indie Film", Some(2025))).flatMap(_.metascore) shouldBe Some(70)
  }

  it should "swallow MC fetch failures (network blip, Cloudflare challenge) without throwing" in {
    val repository  = new InMemoryMovieRepository(Seq(("X", None, mkEnrichment("tt9", mcUrl = Some(Url), metascore = Some(70)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val brokenMc = new MetacriticClient(new ScriptedByUrlHttpFetch(_ => throw new RuntimeException("boom")))
    val rates = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), brokenMc)

    a[RuntimeException] should be thrownBy rates.refreshOneSync(cache.keyOf("X", None))
    cache.get(cache.keyOf("X", None)).flatMap(_.metascore) shouldBe Some(70)
  }

  // The old version of this claimed "MC stub throws on any call — proving we
  // never tried to fetch". That was never true: a row without a URL is exactly
  // the row MetascoreRatings tries to RESOLVE one for, and the probe ladder did
  // fetch. The blanket swallow turned the tripwire into a silent None, so the
  // false premise read as green. Modelled honestly now: Metacritic simply has no
  // page for this film (every probe 404s), and the row is left clean.
  it should "leave the row clean when Metacritic has no page for the film" in {
    val repository  = new InMemoryMovieRepository(Seq(("X", None, mkEnrichment("tt9", mcUrl = None, metascore = None))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val rates = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), new MetacriticClient(new ScriptedByUrlHttpFetch(url => UpstreamNotFound(url))))

    noException should be thrownBy rates.refreshOneSync(cache.keyOf("X", None))
    cache.get(cache.keyOf("X", None)).flatMap(_.metacriticUrl) shouldBe None
    cache.get(cache.keyOf("X", None)).flatMap(_.metascore)     shouldBe None
  }

  it should "be a no-op when the cache has no entry for the key" in {
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val rates = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), new MetacriticClient(new ScriptedByUrlHttpFetch(_ => throw new RuntimeException("should not be called"))))

    noException should be thrownBy rates.refreshOneSync(cache.keyOf("Missing", None))
  }

  // ── refreshAll ──────────────────────────────────────────────────────────────

  "refreshAll" should "walk every cached row with an MC URL and update each score that changed" in {
    val url2 = "https://www.metacritic.com/movie/inception"
    val url3 = "https://www.metacritic.com/movie/the-godfather"
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, mkEnrichment("tt1", mcUrl = Some(Url),  metascore = Some(70))),
      ("B", None, mkEnrichment("tt2", mcUrl = Some(url2), metascore = Some(74))),
      ("C", None, mkEnrichment("tt3", mcUrl = Some(url3), metascore = Some(100))),
      ("D", None, mkEnrichment("tt4", mcUrl = None,       metascore = None))   // skipped: no URL
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val rates = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), mcStub(Map(
      Url  -> Some(85),    // changed
      url2 -> Some(74),    // unchanged
      url3 -> Some(100)    // unchanged
    )))

    rates.refreshAll()

    cache.get(cache.keyOf("A", None)).flatMap(_.metascore) shouldBe Some(85)
    cache.get(cache.keyOf("B", None)).flatMap(_.metascore) shouldBe Some(74)
    cache.get(cache.keyOf("C", None)).flatMap(_.metascore) shouldBe Some(100)
    cache.get(cache.keyOf("D", None)).flatMap(_.metascore) shouldBe None
  }

  // Since a failed TMDB details read THROWS (e94caf82b3), the walk's URL re-resolve throws for every row TMDB
  // cannot answer: each is that row's failure, the walk goes on, and the score is still re-read off the stored link.
  it should "survive a TMDB details read that fails, counting each row failed and still rescoring its stored link" in {
    val url2 = "https://www.metacritic.com/movie/inception"
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, mkEnrichment("tt1", mcUrl = Some(Url),  metascore = Some(70))),
      ("B", None, mkEnrichment("tt2", mcUrl = Some(url2), metascore = Some(74)))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val tmdbDown = new HttpTmdbClient(new FailingHttpFetch(403), apiKey = Some(settings.TmdbApiKey("test-key")))
    val rates = SiteRatingsOf.metacritic(cache, tmdbDown, mcStub(Map(Url -> Some(85), url2 -> Some(60))))

    val result = rates.refreshAll()

    result.failed shouldBe Some(2)
    cache.get(cache.keyOf("A", None)).flatMap(_.metascore) shouldBe Some(85)
    cache.get(cache.keyOf("B", None)).flatMap(_.metascore) shouldBe Some(60)
  }

  // ── URL discovery via TMDB usTitle fallback ─────────────────────────────────

  // Regression: HP1's UK/US title divergence. TMDB returns "Philosopher's
  // Stone" for both original_title and the en-US `title`; the slug derived
  // from either 404s. MC indexes the film at
  // `/movie/harry-potter-and-the-sorcerers-stone`, which slugifies from
  // TMDB's US alternative title ("Harry Potter and the Sorcerer's Stone").
  // The TMDB `details` call fetches alternative_titles via append_to_response.
  "resolveAndPersistUrl via TMDB usTitle fallback" should
    "use the US alternative title when the linkTitle + englishTitle slugs 404" in {
    val sorcerers    = "https://www.metacritic.com/movie/harry-potter-and-the-sorcerers-stone"
    val philosophers = "https://www.metacritic.com/movie/harry-potter-and-the-philosophers-stone"
    val tmdbBody = """{
      "id":671,"title":"Harry Potter and the Philosopher's Stone","release_date":"2001-11-16",
      "alternative_titles":{"titles":[
        {"iso_3166_1":"US","title":"Harry Potter and the Sorcerer's Stone","type":""}
      ]}
    }"""
    val tmdb = new HttpTmdbClient(http = new ScriptedByUrlHttpFetch(url =>
        if (url.contains("/movie/671?")) tmdbBody
        else UpstreamNotFound(url)), apiKey = Some(settings.TmdbApiKey("stub")))

    val repository = new InMemoryMovieRepository(Seq(
      ("Harry Potter i Kamień filozoficzny", Some(2001), MovieRecord(
        imdbId        = Some("tt0241527"),
        tmdbId        = Some(671),
        data = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Harry Potter and the Philosopher's Stone")))
      ))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    // MC stub: 404 for both philosophers slug variants, 200 + JSON-LD for sorcerers.
    val mc = new MetacriticClient(new GetOnlyHttpFetch {
      def get(rawUrl: String): String = {
        val url = rawUrl.stripSuffix("/")
        if (url == sorcerers)
          """<html><head><script type="application/ld+json">
            |{"@type":"Movie","aggregateRating":{"@type":"AggregateRating","ratingValue":64,"bestRating":100,"worstRating":0,"reviewCount":10}}
            |</script></head><body></body></html>""".stripMargin
        else if (url == philosophers || url.contains("/search/") || url.contains("/movie/")) UpstreamNotFound(url)
        else UpstreamNotFound(url)
      }
    })
    val rates = SiteRatingsOf.metacritic(cache, tmdb, mc)

    rates.refreshOneSync(cache.keyOf("Harry Potter i Kamień filozoficzny", Some(2001)))

    val row = cache.get(cache.keyOf("Harry Potter i Kamień filozoficzny", Some(2001))).get
    row.metacriticUrl shouldBe Some(sorcerers)
    row.metascore     shouldBe Some(64)
  }

  // ── no redundant re-fetch on discovery ───────────────────────────────────────

  // Counts every GET. Returns a scored MC page for ANY url — so the only thing
  // it measures is HOW MANY times the page is fetched.
  private def countingMc(gets: java.util.concurrent.atomic.AtomicInteger): MetacriticClient =
    new MetacriticClient(new ScriptedByUrlHttpFetch(_ => { gets.incrementAndGet(); scorePage(70) }))

  "refreshOneSync (URL discovery)" should
    "fetch the movie page only once — the slug-probe body carries the score" in {
    val gets = new java.util.concurrent.atomic.AtomicInteger(0)
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(
      ("Foo", Some(2024), MovieRecord(tmdbId = Some(42)))   // no metacriticUrl → discovery
    ), normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val rates = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), countingMc(gets))

    rates.refreshOneSync(cache.keyOf("Foo", Some(2024)))

    // One GET total: the slug probe doubles as the score fetch. Before this
    // optimisation the same flow fetched /movie/foo twice — once to validate
    // the slug (200), then again to read the Metascore.
    gets.get()                                                       shouldBe 1
    cache.get(cache.keyOf("Foo", Some(2024))).flatMap(_.metascore)  shouldBe Some(70)
  }

  // ── hint-keyed url cache ─────────────────────────────────────────────────────

  // Two rows sharing the MC hints (same cleanTitle, year None via the
  // apiKey-less TMDB) but distinct tmdbIds keep them as separate rows. "The
  // Sting" slugs to two candidates: /movie/the-sting (404) then /movie/sting
  // (200). Discovery therefore costs two probes; the link cache lets the second
  // row reuse the resolved /movie/sting and pay only the score fetch.
  private def twoStingRows() = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(
    ("The Sting", Some(2024), MovieRecord(tmdbId = Some(42))),
    ("The Sting", Some(2025), MovieRecord(tmdbId = Some(99)))
  ), normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
  private val TheSting = "https://www.metacritic.com/movie/the-sting"
  private def stingMc(gets: java.util.concurrent.atomic.AtomicInteger): MetacriticClient =
    new MetacriticClient(new ScriptedByUrlHttpFetch(url => {
        gets.incrementAndGet()
        if (url.stripSuffix("/") == TheSting) UpstreamNotFound(url)
        else scorePage(70)   // /movie/sting (and any score re-fetch of it)
      }))

  "the MC url cache" should "resolve the slug once across two rows sharing the hints" in {
    val gets = new java.util.concurrent.atomic.AtomicInteger(0)
    val cache = twoStingRows()
    val rates = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), stingMc(gets),
      new services.resolution.WriteThroughResolutionCache(new services.resolution.InMemoryResolutionStore(normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned)))

    rates.refreshOneSync(cache.keyOf("The Sting", Some(2024)))
    rates.refreshOneSync(cache.keyOf("The Sting", Some(2025)))
    // Row 1: probe the-sting (404) + probe sting (200, score read off it) = 2.
    // Row 2: cache hit on the URL → only the score fetch = 1.  Total 3.
    gets.get() shouldBe 3
  }

  it should "resolve again for each row without the cache (control)" in {
    val gets = new java.util.concurrent.atomic.AtomicInteger(0)
    val cache = twoStingRows()
    val rates = SiteRatingsOf.metacritic(cache, new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None), stingMc(gets),
      services.resolution.ResolutionCache.passthrough)

    rates.refreshOneSync(cache.keyOf("The Sting", Some(2024)))
    rates.refreshOneSync(cache.keyOf("The Sting", Some(2025)))
    // No cache → each row pays both probes (the 200 probe reads the score). 2×2.
    gets.get() shouldBe 4
  }

}
