package clients.tools

import tools.{DaemonExecutors, HttpFetch, ProxyChain, RealHttpFetch, ResidentialShards, TestWiring}
import services.movies.InMemoryMovieRepository

import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*
import scala.concurrent.{Await, ExecutionContextExecutorService, Future}

/**
 * One-shot fixture recorder. Runs the full production pipeline once
 * against real upstream APIs; every HTTP response flows through
 * `RecordingHttpFetch`, which writes a fixture file under
 * `test/resources/fixtures/$captureDate/` per unique URL. After this
 * exits, the fixture tree contains every byte every client would fetch
 * in normal operation, captured deterministically.
 *
 * Wait semantics — each step blocks until its outputs are fully on disk:
 *
 *   1. `bootCutover()` — the cut-over boot: every venue's scraper runs through
 *      the shared `cinemaScrapeRunner` (fetch → identity intake → archive) on a
 *      bounded pool and is joined, then ONE identity projection makes the films
 *      from the accepted listings and the enrichment it announces is worked to
 *      quiescence (venue detail pages, IMDb-id recovery, the four `*Ratings`).
 *      Every HTTP call any of them makes is recorded into the fixture tree. After
 *      it returns every film has, as far as upstream answers:
 *        - `tmdbId`/`imdbId`/`originalTitle` from TMDB
 *        - IMDb rating (GraphQL CDN) or suggestion-recovered `imdbId`
 *        - MC URL + metascore (slug probe + canonical-page scrape)
 *        - RT URL + Tomatometer (slug probe + canonical-page scrape)
 *        - Filmweb URL + rating (search + info + preview + rating)
 *
 *   2. The sync pass — every film the projection stored is forced once more
 *      through IMDb-id recovery and the four ratings on the calling pool, so a
 *      fixture an async retry dropped still lands on disk.
 *
 *   3. `unscreenedCleanup.removeUnscreened()` — exercise the daily
 *      cleanup pass too; matches what the live deploy does ~20 s after
 *      boot, so fixtures for any "row with no current screenings" code
 *      path are captured.
 *
 *   4. `unscreenedCleanup.stop()` / `movieRepository.close()` — close the
 *      remaining schedulers + Mongo client. The pool threads are
 *      daemon-flagged, so the JVM would exit cleanly without this, but if
 *      anyone ever flips a thread to non-daemon, the explicit shutdown
 *      keeps the recording correct.
 */
object RecordAllDataToFixture {
  def main(args: Array[String]): Unit = {
    // Before any request: the Multikino / biletyna / flicks / Vue chains tunnel through the residential
    // proxy, and the JDK reads this once — see ProxyTunnelAuthentication.
    tools.ProxyTunnelAuthentication.BasicAllowed.applyToJvm()
    new RecordAllDataToFixture(_root_.settings.ProcessConfiguration.resolve()).run()
  }

  /** The process's own Decodo pool — None without its credentials, and every paid route is then direct alone. */
  def processResidentialShards(configuration: _root_.settings.ProcessConfiguration,
                               tls: javax.net.ssl.SSLContext): Option[IndexedSeq[HttpFetch]] =
    ResidentialShards.fromCredentials(configuration.proxyUser, configuration.proxyPassword, tls)
}

/** The recording wiring — an instance `main` builds, so the lazily built fetches, clients
 *  and repositories are the run's own rather than object state. */
final class RecordAllDataToFixture(
  processConfiguration: _root_.settings.ProcessConfiguration,
  // The residential-proxy shards the paid routes below tunnel through — the process's Decodo pool, or a spec's stand-in.
  residentialShards: (_root_.settings.ProcessConfiguration, javax.net.ssl.SSLContext) => Option[IndexedSeq[HttpFetch]] =
    RecordAllDataToFixture.processResidentialShards,
  // The directory holding the capture tree: the repository's checked-in fixtures, or a spec's temporary one.
  fixtureRoot: _root_.settings.FixtureRoot = _root_.settings.FixtureRoot.RepositoryRelative
) extends TestWiring {
  // The fixture directory under test/resources/fixtures/ that this run writes into.
  //   - the removed country-fixture-artifact workflow left it at the default `today` (a fixed,
  //     dateless directory the daily artifact + local sync key off).
  //   - refresh-fixtures.yml sets KINOWO_FIXTURE_DIR=<dd-MM-yyyy> to land the
  //     committed-snapshot corpus in a dated directory.
  // Env-driven (not a sed-rewritten literal) so neither workflow mutates this
  // source — a stale zinc class once shipped a wrong directory and failed the job.
  //
  // A `def`, NOT a `val`: httpFetch (a lazy val) is forced during super-
  // construction, before a subclass `val` would initialise — it would then read
  // captureDate as null and write the whole corpus to `fixtures/null` (the
  // 323-byte-artifact bug). A literal `val` only worked because the compiler
  // inlined it as a constant. A `def` is evaluated fresh on every read, so it is
  // always correct regardless of init order.
  def captureDate: String = new _root_.settings.HarnessConfiguration(processConfiguration.env).recordingFixtureDirectory.fold("today")(_.value)

  override lazy val movieRepository = new InMemoryMovieRepository(normalizer = titleNormalizer)
  override lazy val httpFetch = new RecordingHttpFetch(captureDate, root = fixtureRoot, delegate = new RealHttpFetch())

  // Multikino and Kino Kameralne (biletyna) sit behind a WAF that blocks a datacenter IP,
  // so production fetches them residential-proxy first (Decodo), direct behind it. The
  // recorder builds the same chain over the PROCESS's credentials — the wiring's own
  // configuration is empty and `TestWiring` refuses paid egress (see
  // [[ProxyChain.paidEgressChain]]).
  //
  // The proxy leg fetches through its OWN clients, so a recorder wired as the chain's inner
  // `direct` would never see a proxy-served response and the corpus would silently
  // lack every `www.multikino.pl` / biletyna fixture. So the WHOLE chain is wrapped in
  // recording, capturing the response keyed by the target URL whichever leg served it.
  // Guarded by `RecorderChainCaptureSpec`.
  private lazy val processProxyShards: Option[IndexedSeq[HttpFetch]] = residentialShards(processConfiguration, tlsContext)
  override lazy val multikinoFetch: HttpFetch =
    new RecordingHttpFetch(captureDate, root = fixtureRoot, delegate = services.cinemas.CinemaEgress.multikinoChain(processProxyShards, new RealHttpFetch(), clock, _root_.tools.Stopwatch.System))
  override lazy val biletynaFetch: HttpFetch =
    new RecordingHttpFetch(captureDate, root = fixtureRoot, delegate = ProxyChain.paidEgressChain(processProxyShards, new RealHttpFetch(), clock, _root_.tools.Stopwatch.System))
  // flicks.co.uk and www.cineworld.co.uk (whose venues and chain-wide detail fetch share
  // `flicksFetch`) are Cloudflare-403'd from a datacenter IP, as Vue's films API is: production
  // proxies all three (`EgressWiring`), and so does the recorder. Direct, the runner's IP got 403
  // on every Cineworld detail request (Record scrape fixtures #2238) and the recording-health
  // gate marked the origin REFUSING. Vue keeps production's host-only stickiness for its token cookie.
  override lazy val flicksFetch: HttpFetch =
    new RecordingHttpFetch(captureDate, root = fixtureRoot, delegate = ProxyChain.paidEgressChain(processProxyShards, new RealHttpFetch(), clock, _root_.tools.Stopwatch.System))
  override lazy val vueFetch: HttpFetch =
    new RecordingHttpFetch(captureDate, root = fixtureRoot, delegate = processProxyShards.fold[HttpFetch](new RealHttpFetch())(
      ProxyChain.proxyPrimary(_, new RealHttpFetch(), clock, _root_.tools.Stopwatch.System, keyOf = _root_.tools.StickyShardHttpFetch.hostOnly)))

  // TestWiring stubs the TMDB key to "test-api-key" (fine for replay, where the
  // fixture filename strips api_key). But RECORDING fires the real request, so
  // it needs the real key from the environment — otherwise every TMDB search
  // 401s and no enrichment is captured. The recorded filename is still
  // key-agnostic (RecordingHttpFetch strips api_key), so replay is unaffected.
  override lazy val tmdbClient: clients.TmdbClient =
    new clients.HttpTmdbClient(httpFetch, apiKey = processConfiguration.tmdbApiKey, bodies = new _root_.tools.JsonBodies)

  def run(): Unit = {
    // 1. Production-shape pass: every cinema scrape lands in the identity intake, one
    //    identity projection makes the films from them, and the enrichment it announces
    //    (each film's detail page, IMDb-id recovery, the ratings) is worked to quiescence.
    //    The projection is what gives the sync-pass below anything to enrich: the cache
    //    holds films only once it has run.
    bootCutover()

    // 2. Safety-net pass: see `syncPass`.
    syncPass()

    // 3. Daily cleanup pass — exercises the "rows with no current
    //    screenings" code path so its (lack of) HTTP is captured too.
    unscreenedCleanup.removeUnscreened()

    // 4. Stamp the real capture date into the corpus. The directory name is `today`
    //    (dateless), but Helios bakes the scrape day into its REST URLs, so a
    //    replay must pin `venueClock` to this exact date or every Helios fixture
    //    misses. Poland's day on it is the date this run actually used.
    writeCaptureDate()

    // 5. Close remaining schedulers + Mongo.
    unscreenedCleanup.stop()
    movieRepository.close()
  }

  /**
   * Safety-net pass: synchronously force every cache row through IMDb-id recovery
   * and the four ratings. Belt-and-braces against the async path dropping work —
   * a transient rate-limit blip during the first burst can leave a film's
   * enrichment unfinished. The sync pass re-runs IMDb / MC / RT / FW per row (no
   * scheduled retries), so every fixture file every client would ever touch ends
   * up on disk exactly once.
   *
   * Wrapped in `Try` per row so a single bad upstream (HTTP timeout,
   * parse error, 5xx) skips that row instead of killing the whole
   * loop. `RealHttpFetch` has a 30-s per-request timeout so a hung
   * server can't pin the loop forever.
   * Parallelised across `SyncPassWorkers` threads. CLAUDE.md's
   * "5–10 workers for a single API" cap is the right rule of thumb,
   * but the per-row work fans out across multiple APIs (TMDB / IMDb /
   * MC / RT / FW). Five concurrent rows × ~10 HTTP calls each peaks
   * at ~50 simultaneous in-flight requests, well under TMDB's
   * documented 50 req/s and inside the empirical envelope for the
   * scrape-target sites. Bump or trim if a specific upstream starts
   * rate-limiting.
   *
   * Cache writes (`cache.put`, `cache.putIfPresent`) are already
   * thread-safe via Caffeine + per-tmdbId locks; `RecordingHttpFetch`
   * serialises file writes per path through the filesystem. Output
   * interleaves at line granularity because `println` is synchronised
   * on `System.out` — each row prints one complete line on
   * completion, which keeps the log readable even at 5× concurrency.
   */
  private def syncPass(): Unit = {
    val SyncPassWorkers = 5
    val rows  = movieCache.snapshot()
    val total = rows.size
    println(s"Sync-pass: re-running enrichment for $total cache row(s) across $SyncPassWorkers worker(s)…")
    val startedAt = tools.Stopwatch.start()
    given syncPool: ExecutionContextExecutorService = DaemonExecutors.boundedEC("sync-pass", SyncPassWorkers)
    val done = new AtomicInteger(0)

    val futures = rows.map { row =>
      Future {
        val t0       = tools.Stopwatch.start()
        val outcome  = scala.util.Try(fullySyncOne(row.title, row.year))
        val elapsed  = t0.millis
        val n        = done.incrementAndGet()
        val label    = f"  [$n%3d/$total%3d]"
        val title    = s"'${row.title}' (${row.year.fold("?")(_.toString)})"
        outcome match {
          case scala.util.Success(_)  => println(f"$label done in $elapsed%5d ms · $title")
          case scala.util.Failure(exception) => println(f"$label FAIL  in $elapsed%5d ms · $title — ${exception.getMessage}")
        }
      }
    }

    // Block until every future has completed. `Duration.Inf` rather than a
    // fixed cap so a genuinely slow upstream doesn't truncate the recording
    // mid-run; per-request HTTP timeouts (30 s in `RealHttpFetch`) keep any
    // single call bounded.
    Await.result(Future.sequence(futures), Duration.Inf)
    syncPool.shutdown()
    println(f"Sync-pass: done in ${startedAt.seconds}%.1f s.")
  }

  /** Write `test/resources/fixtures/$captureDate/CAPTURE_DATE` recording the
   *  scrape day (`venueClock`'s Polish day) so a fixture replay can reconstruct the date
   *  the dateless `today` directory no longer carries. */
  private def writeCaptureDate(): Unit = {
    val date = venueClock.todayInPoland.format(java.time.format.DateTimeFormatter.ofPattern("dd-MM-yyyy"))
    val file = new java.io.File(s"test/resources/fixtures/$captureDate/CAPTURE_DATE")
    file.getParentFile.mkdirs()
    java.nio.file.Files.write(
      file.toPath,
      s"date=$date\ncaptured_at=${venueClock.instant.atOffset(java.time.ZoneOffset.UTC)}\n".getBytes("UTF-8"))
    ()
  }
}
