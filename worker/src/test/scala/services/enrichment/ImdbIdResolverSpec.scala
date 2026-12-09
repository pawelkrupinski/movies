package services.enrichment

import java.util.concurrent.atomic.AtomicBoolean
import clients.tools.{FailingHttpFetch, FixtureFile, ScriptedByUrlHttpFetch}
import tools.SpecClock.given

import models.{MovieRecord, Multikino, Source, SourceData, Tmdb}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.events.{ImdbIdMissing, InProcessEventBus}
import services.movies.{CaffeineMovieCache, InMemoryMovieRepository}
import tools.{HttpFetch, RoutingHttpFetch}
import tools.Eventually.eventually
import services.movies.SingleCountryNormalizer.titleNormalizer

/**
 * Tests for `ImdbIdResolver` — the class extracted out of `ImdbRatings` to
 * own the IMDb-id discovery path. Confirms that an `ImdbIdMissing` event
 * triggers a suggestion lookup and the id gets written back to the cache row
 * (from where the EnrichmentReaper picks up the now-eligible IMDb rating).
 * `ImdbRatings`'s rating-refresh behaviour is covered in its own spec; this
 * spec is intentionally narrow.
 */
class ImdbIdResolverSpec extends AnyFlatSpec with Matchers {

  // ── Test scaffolding ────────────────────────────────────────────────────────

  // Serves IMDb's suggestion endpoint (GET only). The `suggestions` map keys
  // are substrings the URL is expected to contain (case-insensitive); the
  // value is the JSON body to return. No POST path needed — the resolver
  // never calls into ratings.
  private def imdbStub(suggestions: Map[String, String]): ImdbClient =
    new ImdbClient(http = new ScriptedByUrlHttpFetch(url =>
      suggestions.collectFirst { case (q, body) if url.toLowerCase(java.util.Locale.ROOT).contains(q.toLowerCase(java.util.Locale.ROOT)) => body }
        .getOrElse(throw new RuntimeException(s"no stubbed suggestion for $url"))))

  /** An IMDb whose suggestion endpoint answers as `answer` does. */
  private def imdbAnswering(answer: String => String): ImdbClient =
    new ImdbClient(http = new ScriptedByUrlHttpFetch(answer))


  // ── onImdbIdMissing ─────────────────────────────────────────────────────────

  "onImdbIdMissing" should "find the IMDb id via the suggestion endpoint and write it back to the cache" in {
    val bus = new InProcessEventBus()
    val tmdbOnly = MovieRecord(
      tmdbId = Some(1024),
      data   = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Mortal Kombat II")))
    )
    val repository  = new InMemoryMovieRepository(Seq(("Mortal Kombat 2", Some(2026), tmdbOnly)), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val resolver = ImdbIdResolverOf(cache, imdbStub(
      Map("suggestion" -> FixtureFile.resource("/fixtures/imdb/suggestion_mortal_kombat_ii.json"))
    ), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    bus.subscribe(resolver.onImdbIdMissing)

    bus.publish(ImdbIdMissing("Mortal Kombat 2", Some(2026), "Mortal Kombat II"))

    eventually {
      cache.get(cache.keyOf("Mortal Kombat 2", Some(2026))).flatMap(_.imdbId) shouldBe Some("tt17490712")
    }
  }

  it should "never give a second film the imdbId another film already holds" in {
    // Two read-model films sharing one imdbId show one film's ratings on the other.
    val bus     = new InProcessEventBus()
    val holder  = MovieRecord(tmdbId = Some(999), imdbId = Some("tt17490712"))
    val seeking = MovieRecord(tmdbId = Some(1024),
      data = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Mortal Kombat II"))))
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(
      Seq(("Mortal Kombat", Some(1995), holder), ("Mortal Kombat 2", Some(2026), seeking)), normalizer = titleNormalizer),
      normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val resolver = ImdbIdResolverOf(cache, imdbStub(Map("suggestion" -> FixtureFile.resource("/fixtures/imdb/suggestion_mortal_kombat_ii.json"))), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    bus.subscribe(resolver.onImdbIdMissing)
    bus.publish(ImdbIdMissing("Mortal Kombat 2", Some(2026), "Mortal Kombat II"))
    resolver.drain()
    cache.get(cache.keyOf("Mortal Kombat 2", Some(2026))).flatMap(_.imdbId) shouldBe None
    cache.get(cache.keyOf("Mortal Kombat", Some(1995))).flatMap(_.imdbId) shouldBe Some("tt17490712")
  }

  it should "leave a row with no TMDB id to the identity resolver's fallback source, and a TMDB-linked row's id as it is" in {
    // A film TMDB has no record of takes its IMDb id from the identity resolver's fallback source, on every fact it
    // publishes (`ResolverDecision.fallback`): a title search here guessed PL "Lalka" (2026) the 1968 film's id.
    def run(tmdbId: Option[Int], imdbId: Option[String]): Option[String] = {
      val bus   = new InProcessEventBus()
      val row   = MovieRecord(tmdbId = tmdbId, imdbId = imdbId,
        data = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Mortal Kombat II"))))
      val cache = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Mortal Kombat 2", Some(2026), row)), normalizer = titleNormalizer),
        normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
      val resolver = ImdbIdResolverOf(cache, imdbStub(Map("suggestion" -> FixtureFile.resource("/fixtures/imdb/suggestion_mortal_kombat_ii.json"))), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
      bus.subscribe(resolver.onImdbIdMissing)
      bus.publish(ImdbIdMissing("Mortal Kombat 2", Some(2026), "Mortal Kombat II"))
      resolver.drain()
      cache.get(cache.keyOf("Mortal Kombat 2", Some(2026))).flatMap(_.imdbId)
    }
    run(tmdbId = None, imdbId = None) shouldBe None
    run(tmdbId = None, imdbId = Some("tt1477111")) shouldBe Some("tt1477111")
    run(tmdbId = Some(1024), imdbId = Some("tt1477111")) shouldBe Some("tt1477111")
    run(tmdbId = Some(1024), imdbId = None) shouldBe Some("tt17490712")
  }

  // The search runs off the row's lock: a TMDB resolution that lands its id (and TMDB's IMDb id) while the
  // search is out must not have its id replaced by the search's answer when the search writes back.
  it should "leave the id a TMDB resolution set while the search was out" in {
    val bus   = new InProcessEventBus()
    val row   = MovieRecord(tmdbId = Some(1024),
      data = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Mortal Kombat II"))))
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Mortal Kombat 2", Some(2026), row)), normalizer = titleNormalizer),
      normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val key   = cache.keyOf("Mortal Kombat 2", Some(2026))
    val resolver = ImdbIdResolverOf(cache, new ImdbClient(http = new ScriptedByUrlHttpFetch(_ => {
      cache.putIfPresent(key, _.copy(imdbId = Some("tt0000001")))
      FixtureFile.resource("/fixtures/imdb/suggestion_mortal_kombat_ii.json")
    })), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    bus.subscribe(resolver.onImdbIdMissing)
    bus.publish(ImdbIdMissing("Mortal Kombat 2", Some(2026), "Mortal Kombat II"))
    resolver.drain()
    cache.get(key).flatMap(_.imdbId) shouldBe Some("tt0000001")
  }

  /**
   * A cinema's programme banner is part of the row's title, and IMDb has never heard
   * of it. TMDB was always asked both ways — `resolveTmdbId` runs its candidates
   * through `searchTitleCandidates`, which splits a `"X | Y"` pipe — while this path
   * went out with the banner attached and could only miss:
   * `ImdbIdMissing(search='Ghost in the Shell | Kino Azji')` → no match, for a film
   * IMDb knows. Costing that row an imdbId costs it the tmdbId `findByImdbId` would
   * have recovered from the id.
   *
   * The stub answers ONLY the de-decorated query, so a resolver that asks with the
   * banner attached gets nothing and the id never lands.
   */
  it should "see through a programme banner the base title is buried in" in {
    val bus = new InProcessEventBus()
    val decorated = MovieRecord(tmdbId = Some(9323))
    val repository = new InMemoryMovieRepository(
      Seq(("Ghost in the Shell | Kino Azji", Some(1995), decorated)), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val resolver = ImdbIdResolverOf(cache, new ImdbClient(http = new ScriptedByUrlHttpFetch(url =>
      // The banner never reaches IMDb: only the bare film title answers.
      if (url.toLowerCase(java.util.Locale.ROOT).contains("kino") || url.toLowerCase(java.util.Locale.ROOT).contains("azji")) """{"d":[]}"""
      else FixtureFile.resource("/fixtures/imdb/suggestion_ghost_in_the_shell.json"))), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    bus.subscribe(resolver.onImdbIdMissing)

    bus.publish(ImdbIdMissing(
      "Ghost in the Shell | Kino Azji", Some(1995), "Ghost in the Shell | Kino Azji"))

    eventually {
      cache.get(cache.keyOf("Ghost in the Shell | Kino Azji", Some(1995))).flatMap(_.imdbId) shouldBe
        Some("tt0113568")
    }
  }

  /** IMDb down when the film's `ImdbIdMissing` fired: the lookup failed, was logged and never asked again (nothing
   *  else re-asks a missing id outside Poland), so the film never got its IMDb rating. A failed lookup waits on a
   *  doubling backoff — one wait per film, however long the outage — and is asked again until IMDb answers. */
  it should "retry a lookup IMDb failed, on a growing backoff, until IMDb answers" in {
    val clock     = new tools.MutableClock(java.time.Instant.parse("2026-10-04T10:00:00Z"))
    val scheduler = new tools.ManualScheduler(clock)
    val asked     = new java.util.concurrent.atomic.AtomicInteger()
    val down = new AtomicBoolean(true)
    val row   = MovieRecord(tmdbId = Some(1024), data = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Mortal Kombat II"))))
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Mortal Kombat 2", Some(2026), row)), normalizer = titleNormalizer),
      normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val resolver = ImdbIdResolverOf(cache, imdbAnswering { url =>
      asked.incrementAndGet()
      if (down.get) throw new tools.HttpStatusException(503, "GET", url, retryAfter = None)
      FixtureFile.resource("/fixtures/imdb/suggestion_mortal_kombat_ii.json")
    }, retries = scheduler, random = () => 0.0, stopwatch = _root_.tools.SpecStopwatch.Frozen, executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    val bus = new InProcessEventBus()
    bus.subscribe(resolver.onImdbIdMissing)
    bus.publish(ImdbIdMissing("Mortal Kombat 2", Some(2026), "Mortal Kombat II"))
    bus.publish(ImdbIdMissing("Mortal Kombat 2", Some(2026), "Mortal Kombat II")) // a second trigger waits on the same retry
    resolver.drain()
    val key = cache.keyOf("Mortal Kombat 2", Some(2026))
    cache.get(key).flatMap(_.imdbId) shouldBe None

    // An hour of outage: the waits double (30 s, 1, 2, 4, 8, 16 min with no jitter), so a handful of asks, not a loop.
    val beforeOutage = asked.get
    (1 to 60).foreach { _ => scheduler.advance(java.time.Duration.ofMinutes(1)); resolver.drain() }
    val retried = asked.get - beforeOutage
    retried should (be > 0 and be <= 6 * 2) // each attempt asks the suggestion endpoint for the title's forms
    cache.get(key).flatMap(_.imdbId) shouldBe None

    down.set(false)
    scheduler.advance(java.time.Duration.ofHours(1)); resolver.drain()
    cache.get(key).flatMap(_.imdbId) shouldBe Some("tt17490712")
  }

  // A deterministic failure (TaskWorker.isDeterministic) replays on every retry: it is the answer, not an outage.
  it should "not retry a lookup whose failure would only replay" in {
    val clock     = new tools.MutableClock(java.time.Instant.parse("2026-10-04T10:00:00Z"))
    val scheduler = new tools.ManualScheduler(clock)
    val asked     = new java.util.concurrent.atomic.AtomicInteger()
    val row   = MovieRecord(tmdbId = Some(1024))
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Nothing Known", Some(2026), row)), normalizer = titleNormalizer),
      normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val resolver = ImdbIdResolverOf(cache, imdbAnswering { url => asked.incrementAndGet(); throw new IllegalArgumentException(s"malformed query $url") },
      retries = scheduler, random = () => 0.0, stopwatch = _root_.tools.SpecStopwatch.Frozen, executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    resolver.onImdbIdMissing(ImdbIdMissing("Nothing Known", Some(2026), "Nothing Known"))
    resolver.drain()
    val first = asked.get
    scheduler.advance(java.time.Duration.ofDays(1)); resolver.drain()
    asked.get shouldBe first
  }

  // A hermetic replay's wire answers a retry as it answered the first ask, so a retry there only raced the pass's
  // snapshot on the wall clock (Verify scrape recording #2245): with retries off, a failed lookup is never asked again.
  it should "not retry a failed lookup when its wiring turns retries off" in {
    val clock     = new tools.MutableClock(java.time.Instant.parse("2026-10-04T10:00:00Z"))
    val scheduler = new tools.ManualScheduler(clock)
    val asked     = new java.util.concurrent.atomic.AtomicInteger()
    val row   = MovieRecord(tmdbId = Some(1024))
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Swan Lake", Some(2027), row)), normalizer = titleNormalizer),
      normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val resolver = ImdbIdResolverOf(cache, imdbAnswering { url =>
      asked.incrementAndGet(); throw new java.io.IOException(s"HERMETIC: no recorded fixture for $url")
    }, retries = scheduler, retriesFailures = false, random = () => 0.0, stopwatch = _root_.tools.SpecStopwatch.Frozen, executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    resolver.onImdbIdMissing(ImdbIdMissing("Swan Lake", Some(2027), "Swan Lake"))
    resolver.drain()
    val first = asked.get
    first should be > 0
    scheduler.advance(java.time.Duration.ofDays(1)); resolver.drain()
    asked.get shouldBe first
  }

  "ImdbIdRetryPolicy.retryDelay" should "double from a minute to six hours, jittered, and wait at least what the source asked" in {
    val failure = new RuntimeException("down")
    ImdbIdRetryPolicy.retryDelay(0, failure, random = 1.0) shouldBe ImdbIdRetryPolicy.FirstRetryDelay
    ImdbIdRetryPolicy.retryDelay(0, failure, random = 0.0) shouldBe ImdbIdRetryPolicy.FirstRetryDelay / 2
    ImdbIdRetryPolicy.retryDelay(3, failure, random = 1.0) shouldBe ImdbIdRetryPolicy.FirstRetryDelay * 8
    ImdbIdRetryPolicy.retryDelay(40, failure, random = 1.0) shouldBe ImdbIdRetryPolicy.MaxRetryDelay
    val throttled = new tools.HttpStatusException(429, "GET", "u", retryAfter = Some(scala.concurrent.duration.Duration(20, "minutes")))
    ImdbIdRetryPolicy.retryDelay(0, throttled, random = 0.0) shouldBe scala.concurrent.duration.Duration(20, "minutes")
  }

  it should "wait for a spent OMDb budget's reset, past the six-hour cap, when OMDb was the rung that could not ask" in {
    import scala.concurrent.duration._
    val spent  = new OMDbClient.BudgetSpentException(OmdbAsk.NewFilm, java.time.Instant.EPOCH, 14.hours)
    val ladder = new RuntimeException("no rung answered")
    ladder.addSuppressed(spent)
    ImdbIdRetryPolicy.retryDelay(0, ladder, random = 0.0) shouldBe 14.hours
    ImdbIdRetryPolicy.retryDelay(0, ladder, random = 1.0) shouldBe 14.hours + 30.seconds // the jitter, so films part
  }

  /** The search title is one venue's title for the film, and which venue's depends on history: the first draft that
   *  took the film keeps its title (`ScopeDrafting`), so a film whose take arrived late -- TMDB down meanwhile --
   *  searched as its other listings call it. PL "Samson i Dalila" (2026) is found only as "Opera-samson i dalila", and
   *  lost its IMDb id after an outage (Main #2617). Every title the film's venues publish is searched before the film is
   *  concluded unmatched; after every other rung, so a film the search title finds asks nothing more. */
  it should "search the film's other venue titles when its search title finds nothing" in {
    val listed = MovieRecord(tmdbId = Some(1024),
      data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Mortal Kombat II"))))
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Mortal Kombat 2", Some(2026), listed)),
      normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val resolver = ImdbIdResolverOf(cache, imdbAnswering(url =>
      if (java.net.URLDecoder.decode(url, java.nio.charset.StandardCharsets.UTF_8).toLowerCase(java.util.Locale.ROOT).contains("kombat ii"))
        FixtureFile.resource("/fixtures/imdb/suggestion_mortal_kombat_ii.json")
      else """{"d":[]}"""), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)

    resolver.resolveSync("Mortal Kombat 2", Some(2026), "Mortal Kombat 2")
    cache.get(cache.keyOf("Mortal Kombat 2", Some(2026))).flatMap(_.imdbId) shouldBe Some("tt17490712")
  }

  it should "no-op when the suggestion endpoint returns nothing usable" in {
    val bus = new InProcessEventBus()
    val tmdbOnly = MovieRecord(
      tmdbId = Some(1),
      data   = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Imaginary Film")))
    )
    val repository  = new InMemoryMovieRepository(Seq(("Imaginary Film", None, tmdbOnly)), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    repository.upserts.clear()
    val resolver = ImdbIdResolverOf(cache, imdbStub(Map("suggestion" -> """{"d":[]}""")), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    bus.subscribe(resolver.onImdbIdMissing)

    noException should be thrownBy bus.publish(ImdbIdMissing("Imaginary Film", None, "Imaginary Film"))
    resolver.drain() // the resolve ran to completion, and wrote nothing
    repository.upserts shouldBe empty
  }

  it should "be a no-op when the row already has an imdbId (stale event raced with another resolver)" in {
    val bus = new InProcessEventBus()
    val resolved = MovieRecord(
      imdbId = Some("tt9999"), imdbRating = Some(8.0),
      tmdbId = Some(1),
      data   = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Foo")))
    )
    val repository  = new InMemoryMovieRepository(Seq(("Foo", None, resolved)), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    repository.upserts.clear()
    // Stub that THROWS if findId or any HTTP call lands — confirms the
    // resolver short-circuits before hitting IMDb when the id is already
    // present on the row.
    val resolver = ImdbIdResolverOf(cache, new ImdbClient(http = new FailingHttpFetch((method, _) => new RuntimeException(s"$method should not be called"))), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    bus.subscribe(resolver.onImdbIdMissing)

    noException should be thrownBy bus.publish(ImdbIdMissing("Foo", None, "Foo"))
    resolver.drain() // the resolve ran to completion, and wrote nothing
    repository.upserts shouldBe empty
  }

  // ── Letterboxd id-crosswalk backstop ────────────────────────────────────────

  "the Letterboxd backstop" should "recover the imdbId from the film's Letterboxd page when IMDb abstains" in {
    val tmdbOnly = MovieRecord(
      tmdbId = Some(5252),
      data   = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Another Obscure Film"), releaseYear = Some(2017)))
    )
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Another Obscure Film", Some(2017), tmdbOnly)), normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val letterboxd = new LetterboxdIdResolver(new LetterboxdClient(
      RoutingHttpFetch.getOnly(Seq("/tmdb/5252/" ->
        """<html><body data-tmdb-id="5252" data-tmdb-type="movie"><a href="https://www.imdb.com/title/tt7002002/">imdb</a></body></html>"""))))
    val resolver = ImdbIdResolverOf(cache, imdbStub(Map("suggestion" -> """{"d":[]}""")),
      letterboxdIdResolver = Some(letterboxd), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)

    resolver.resolveSync("Another Obscure Film", Some(2017), "Another Obscure Film")
    cache.get(cache.keyOf("Another Obscure Film", Some(2017))).flatMap(_.imdbId) shouldBe Some("tt7002002")
  }

  "the OMDb backstop" should "recover the imdbId via OMDb for a TMDB film TMDB gave none when the whole IMDb ladder abstains" in {
    // A TMDB film with no IMDb cross-reference (no Letterboxd wired) that IMDb's suggestion
    // endpoint doesn't index — the Malayalam/Indian long tail OMDb's English DB
    // covers. This is the rung that would previously only fire on the daily sweep.
    val noImdb = MovieRecord(tmdbId = Some(7701))
    val cache  = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Varavu", Some(2026), noImdb)), normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val omdb   = new OMDbClient(RoutingHttpFetch.getOnly(Seq("?t=" ->
      """{"Title":"Varavu","Year":"2026","imdbID":"tt37963237","Director":"Shaji Kailas","Response":"True"}""")),
      apiKey = Some(settings.OmdbApiKey("stub")), clock = tools.SpecClock.Pinned)
    val resolver = ImdbIdResolverOf(cache, imdbStub(Map("suggestion" -> """{"d":[]}""")),
      omdb = Some(omdb), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)

    resolver.resolveSync("Varavu", Some(2026), "Varavu")
    cache.get(cache.keyOf("Varavu", Some(2026))).flatMap(_.imdbId) shouldBe Some("tt37963237")
  }

  "the Cinemeta backstop" should "recover the imdbId via Cinemeta when every earlier rung (incl. OMDb) abstains" in {
    val noImdb = MovieRecord(tmdbId = Some(7702))
    val cache  = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Cactus Pears", Some(2026), noImdb)), normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val cinemeta = new CinemetaClient(RoutingHttpFetch.getOnly(Seq("search=" ->
      """{"metas":[{"id":"tt31000001","type":"movie","name":"Cactus Pears","releaseInfo":"2026"}]}""")))
    val resolver = ImdbIdResolverOf(cache, imdbStub(Map("suggestion" -> """{"d":[]}""")),
      cinemeta = Some(cinemeta), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)

    resolver.resolveSync("Cactus Pears", Some(2026), "Cactus Pears")
    cache.get(cache.keyOf("Cactus Pears", Some(2026))).flatMap(_.imdbId) shouldBe Some("tt31000001")
  }

  it should "still reach Cinemeta when OMDb cannot be read (down, or its daily quota spent)" in {
    val noImdb = MovieRecord(tmdbId = Some(7702))
    val cache  = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Cactus Pears", Some(2026), noImdb)), normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val omdb   = new OMDbClient(new ScriptedByUrlHttpFetch(url => throw new tools.HttpStatusException(401, "GET", url, None)), apiKey = Some(settings.OmdbApiKey("stub")), clock = tools.SpecClock.Pinned)
    val cinemeta = new CinemetaClient(RoutingHttpFetch.getOnly(Seq("search=" ->
      """{"metas":[{"id":"tt31000001","type":"movie","name":"Cactus Pears","releaseInfo":"2026"}]}""")))
    val resolver = ImdbIdResolverOf(cache, imdbStub(Map("suggestion" -> """{"d":[]}""")),
      omdb = Some(omdb), cinemeta = Some(cinemeta), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)

    resolver.resolveSync("Cactus Pears", Some(2026), "Cactus Pears")
    cache.get(cache.keyOf("Cactus Pears", Some(2026))).flatMap(_.imdbId) shouldBe Some("tt31000001")
  }

  // ── a failed rung is not a "no match" ───────────────────────────────────────

  private def imdbDown: ImdbClient = new ImdbClient(http = new ScriptedByUrlHttpFetch(url => throw new tools.HttpStatusException(503, "GET", url, None)))

  "the ladder" should "throw, not conclude 'no match', when IMDb's read failed and no backstop answered" in {
    // IMDb's suggestion endpoint blocked used to come back as None and be logged (and
    // stamped done for good) as "no match".
    val cache    = new CaffeineMovieCache(new InMemoryMovieRepository(normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val resolver = ImdbIdResolverOf(cache, imdbDown, stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    a[tools.HttpStatusException] should be thrownBy resolver.lookupId("Mortal Kombat II", Some(2026))
  }

  it should "still take a later rung's answer when an earlier rung failed" in {
    val cache    = new CaffeineMovieCache(new InMemoryMovieRepository(normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val cinemeta = new CinemetaClient(RoutingHttpFetch.getOnly(Seq("search=" ->
      """{"metas":[{"id":"tt31000001","type":"movie","name":"Cactus Pears","releaseInfo":"2026"}]}""")))
    val resolver = ImdbIdResolverOf(cache, imdbDown, cinemeta = Some(cinemeta), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    resolver.lookupId("Cactus Pears", Some(2026)) shouldBe Some("tt31000001")
  }

  // ── hint-keyed cache ─────────────────────────────────────────────────────────

  private def countingImdb(calls: java.util.concurrent.atomic.AtomicInteger): ImdbClient =
    new ImdbClient(http = new ScriptedByUrlHttpFetch(_ => {
      calls.incrementAndGet()
      FixtureFile.resource("/fixtures/imdb/suggestion_mortal_kombat_ii.json")
    }))

  "lookupId" should "read a yearless row's year off its bracketed title, so a far-off namesake is refused" in {
    // Cultplex lists "It (1990)" with no year field. Searched as "It" with no year, the one
    // movie IMDb titles "It" — the 2017 film — bound, and two films shared tt1396484.
    // Recorded from the hard-clusters UK responses.
    val resolver = ImdbIdResolverOf(
      new CaffeineMovieCache(new InMemoryMovieRepository(Seq.empty, normalizer = titleNormalizer),
        normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated(),
      imdbStub(Map("suggestion" -> FixtureFile.resource("/fixtures/imdb/suggestion_it.json"))), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    resolver.lookupId("It (1990)", None) shouldBe None
    resolver.lookupId("It (2017)", None) shouldBe Some("tt1396484")
  }

  "the IMDb id cache" should "look up the same search once for two lookupId calls" in {
    val calls = new java.util.concurrent.atomic.AtomicInteger(0)
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val resolver = ImdbIdResolverOf(cache, countingImdb(calls),
      imdbIdCache = new services.resolution.WriteThroughResolutionCache(new services.resolution.InMemoryResolutionStore(normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned)), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)

    resolver.lookupId("Mortal Kombat II", Some(2026)) shouldBe Some("tt17490712")
    resolver.lookupId("Mortal Kombat II", Some(2026)) shouldBe Some("tt17490712")
    calls.get() shouldBe 1
  }

  it should "look up on every call without a cache (control)" in {
    val calls = new java.util.concurrent.atomic.AtomicInteger(0)
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val resolver = ImdbIdResolverOf(cache, countingImdb(calls),
      imdbIdCache = services.resolution.ResolutionCache.passthrough, stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)

    resolver.lookupId("Mortal Kombat II", Some(2026))
    resolver.lookupId("Mortal Kombat II", Some(2026))
    calls.get() shouldBe 2
  }

  // ── Wikidata fallback ────────────────────────────────────────────────────────

  it should "use the Wikidata fallback when both IMDb suggestion and director paths return nothing" in {
    val bus = new InProcessEventBus()
    // A film with a real Filmweb entity URL but no IMDb match from the suggestion endpoint
    val record = MovieRecord(
      tmdbId     = Some(1024),
      filmwebUrl = Some("https://www.filmweb.pl/film/Popiol+i+diament-1958-1118"),
      data       = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Ashes and Diamonds")))
    )
    val repository = new InMemoryMovieRepository(Seq(("Popiół i diament", Some(1958), record)), normalizer = titleNormalizer)
    val cache      = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    // IMDb suggestion returns no match; Wikidata stub returns tt0052080 for filmweb id 1118
    val wikidataStub = new WikidataClient(clients.tools.UrlFragmentHttpFetch(
      "haswbstatement" -> """{"query":{"search":[{"title":"Q722281"}]}}""",
      "wbgetentities"  -> """{"entities":{"Q722281":{"claims":{"P345":[{"mainsnak":{"datavalue":{"value":"tt0052080"}}}]}}}}"""))
    val resolver = ImdbIdResolverOf(cache, imdbStub(Map("suggestion" -> """{"d":[]}""")),
      wikidata = Some(wikidataStub), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    bus.subscribe(resolver.onImdbIdMissing)

    bus.publish(ImdbIdMissing("Popiół i diament", Some(1958), "Ashes and Diamonds"))

    eventually {
      cache.get(cache.keyOf("Popiół i diament", Some(1958))).flatMap(_.imdbId) shouldBe Some("tt0052080")
    }
  }

  it should "recover the imdbId from the Wikidata harvest, leaving the RT and Metacritic links to their rating tasks" in {
    val bus = new InProcessEventBus()
    // A film with no imdbId AND no RT/MC page URL yet. The claims call also names RT and MC
    // slugs, but writing them here raced the rating tasks resolving the same row: PL
    // convergence 2026-09-30 fetched Wikidata's stale "m/1016356-pippi_longstocking" (404)
    // in some runs and not others, whichever thread read the row first. Those tasks own
    // their links; the harvest recovers the id.
    val record = MovieRecord(
      tmdbId     = Some(603),
      filmwebUrl = Some("https://www.filmweb.pl/film/Matrix-1999-33986"),
      data       = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("The Matrix")))
    )
    val repository = new InMemoryMovieRepository(Seq(("Matrix", Some(1999), record)), normalizer = titleNormalizer)
    val cache      = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val wikidataStub = new WikidataClient(new ScriptedByUrlHttpFetch(url =>
      if (url.contains("haswbstatement")) """{"query":{"search":[{"title":"Q83495"}]}}"""
      else if (url.contains("wbgetentities"))
        """{"entities":{"Q83495":{"claims":{
          |"P345":[{"mainsnak":{"datavalue":{"value":"tt0133093"}}}],
          |"P1258":[{"mainsnak":{"datavalue":{"value":"m/the_matrix"}}}],
          |"P1712":[{"mainsnak":{"datavalue":{"value":"movie/the-matrix"}}}]
          |}}}}""".stripMargin
      else throw new RuntimeException(s"unexpected url: $url")))
    val resolver = ImdbIdResolverOf(cache, imdbStub(Map("suggestion" -> """{"d":[]}""")),
      wikidata = Some(wikidataStub), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    bus.subscribe(resolver.onImdbIdMissing)

    bus.publish(ImdbIdMissing("Matrix", Some(1999), "The Matrix"))

    eventually {
      val row = cache.get(cache.keyOf("Matrix", Some(1999)))
      row.flatMap(_.imdbId) shouldBe Some("tt0133093")
    }
    val row = cache.get(cache.keyOf("Matrix", Some(1999)))
    row.flatMap(_.rottenTomatoesUrl) shouldBe None
    row.flatMap(_.metacriticUrl)     shouldBe None
    locally {
    }
  }

  it should "skip the Wikidata fallback when filmwebUrl is a search redirect (no entity id)" in {
    val bus = new InProcessEventBus()
    val record = MovieRecord(
      tmdbId     = Some(1025),
      filmwebUrl = Some("https://www.filmweb.pl/search?query=Unknown+Film"),
      data       = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Unknown Film")))
    )
    val repository = new InMemoryMovieRepository(Seq(("Unknown Film", Some(2024), record)), normalizer = titleNormalizer)
    val cache      = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    repository.upserts.clear()
    val wikidataThrows = new WikidataClient(new FailingHttpFetch((_, _) => new RuntimeException("Wikidata should not be called for search URLs")))
    val resolver = ImdbIdResolverOf(cache, imdbStub(Map("suggestion" -> """{"d":[]}""")),
      wikidata = Some(wikidataThrows), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    bus.subscribe(resolver.onImdbIdMissing)

    noException should be thrownBy bus.publish(ImdbIdMissing("Unknown Film", Some(2024), "Unknown Film"))
    resolver.drain() // the resolve ran to completion, and wrote nothing
    repository.upserts shouldBe empty
  }

  // ── Director-based disambiguation ───────────────────────────────────────────

  "onImdbIdMissing" should "use director data from the cache record when the film is listed under a different title on IMDb" in {
    // The film is in our cache as "Nasz Film" but IMDb lists it under "IMDb Title"
    // (AKA / foreign-title situation). parseSuggestions finds no title match → None.
    // The director fallback reads the director from the cache record and confirms
    // the match via a details POST.
    val bus = new InProcessEventBus()
    // director is derived from sourceData — pass via data map
    val tmdbOnly = MovieRecord(
      tmdbId = Some(1024),
      data   = Map[Source, SourceData](Tmdb -> SourceData(
        originalTitle = Some("Nasz Film"),
        director      = Seq("Jakub Pączek")
      ))
    )
    val repository = new InMemoryMovieRepository(Seq(("Nasz Film", Some(2026), tmdbOnly)), normalizer = titleNormalizer)
    val cache      = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    // IMDb suggestion returns the film under a different title
    val suggestionBody =
      """{"d":[{"id":"tt9999999","l":"IMDb Title","q":"feature","qid":"movie","rank":1}]}"""
    // IMDb stores director without diacritics; record has the Polish form — deburr match
    val detailsBody =
      """{"data":{"title":{"titleText":{"text":"IMDb Title"},"originalTitleText":{"text":"IMDb Title"},
        |"releaseYear":null,"runtime":null,"ratingsSummary":{"aggregateRating":0,"voteCount":0},
        |"countriesOfOrigin":{"countries":[]},"primaryImage":null,
        |"principalCredits":[{"category":{"id":"director"},"credits":[
        |  {"name":{"nameText":{"text":"Jakub Paczek"}}}
        |]}]}}}""".stripMargin
    val resolver = ImdbIdResolverOf(cache, new ImdbClient(http = new HttpFetch {
      def get(url: String): String = suggestionBody
      override def post(url: String, body: String, contentType: String): String = detailsBody
    }), stopwatch = _root_.tools.SpecStopwatch.Frozen, retries = tools.DaemonExecutors.scheduler("imdb-id-retry"), executionContext = tools.DaemonExecutors.virtualThreadEC("imdb-id-resolver"), sleep = tools.Sleep.Blocking)
    bus.subscribe(resolver.onImdbIdMissing)
    bus.publish(ImdbIdMissing("Nasz Film", Some(2026), "Nasz Film"))
    eventually {
      cache.get(cache.keyOf("Nasz Film", Some(2026))).flatMap(_.imdbId) shouldBe Some("tt9999999")
    }
  }
}
