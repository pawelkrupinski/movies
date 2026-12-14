package modules.wiring

import clients.{HttpTmdbClient, TmdbClient}
import services.UptimeSampling
import services.enrichment.{FilmwebClient, ImdbClient, ImdbSearch, LetterboxdClient, LetterboxdIdResolver, MetacriticClient, MongoOmdbBudget, OMDbClient, OmdbBudget, RottenTomatoesClient, WikidataClient}
import services.metrics.worker.WorkerHttpMetrics
import tools.{CircuitBreakerMeter, FleetHostPace, GetFailures, HostCircuitBreakerHttpFetch, HostWait, HttpFetch, HttpTelemetry, InMemoryFleetHostPace, MongoFleetHostPace, MongoUnrecoveredHosts, OutcomeCounting, PacedHttpFetch, RealHttpFetch, RetryingHttpFetch, ThrottledHttpFetch, TlsTrust, UnrecoveredHosts}

/** The two phase-labelled HTTP chains over ONE wire leaf, and the third-party
 *  metadata / rating / resolution clients that draw from the `enrich` one.
 *  Cinema-site egress (proxies, Zyte) is [[EgressWiring]]. */
trait HttpWiring { self: WorkerWiring =>

  // `cinemaScraperCatalog.scrapeHosts` is passed BY-NAME (the catalog fetches
  // through this very `httpFetch`, so eager evaluation would cycle). It's forced
  // once on the first request and tells the monitor which hosts are cinema
  // scrapes — suppressed, since RetryingCinemaScraper already tracks each cinema
  // under its displayName.
  // The chain, outermost first (built by `phaseFetch` and `HttpWiring.pacedWire`):
  //   HttpTelemetry(UptimeSampling) -> fleet PacedHttpFetch -> ThrottledHttpFetch -> RetryingHttpFetch
  //     -> HostCircuitBreakerHttpFetch -> per-process PacedHttpFetch -> HttpTelemetry(OutcomeCounting) -> RealHttpFetch.
  // The uptime telemetry is outermost so the paces' and the gate's waits don't skew uptime, and a breaker's
  // fast-fail still shows as the real unavailability.
  // The fleet PacedHttpFetch holds every worker of the fleet to a host's fleet-wide interval (FleetHostPace).
  // ThrottledHttpFetch is the per-host 429 gate: it pauses ALL callers to a rate-limited host together
  // (honoring Retry-After) instead of each of the ~12 concurrent TMDB callers retrying independently into the
  // same burst. Outside the per-process pace, so a real Retry-After still overrides the steady pace.
  // RetryingHttpFetch asks a timeout, a lost connection or a server error again on the spot, each try
  // through the breaker.
  // The per-host circuit breaker: after a few consecutive timeouts/5xx from a host it OPENS and fast-fails
  // every further call to that host for a cooldown, so a slow/hanging origin (Helios's restapi, 2026-06-23)
  // stops pinning the ParallelDetailFetch slots for its whole timeout on every call. Generalises
  // RealHttpFetch's static per-host timeout policy (HostPolicies) to any host, with no allowlist.
  // The per-process PacedHttpFetch is the PROACTIVE half of rate-limit handling, pacing the hosts whose
  // HostPolicies row names a minRequestInterval (Filmstarts) so we stay under the limit instead of
  // rediscovering it via 429 every sweep. Inside the breaker so a fast-failed call never waits for (or
  // consumes) a slot.
  // The outcome-counting telemetry is INNERMOST (around the leaf RealHttpFetch): it tallies every wire attempt's outcome
  // into kinowo_worker_http_total for THIS country under the chain's call PHASE label. Innermost is
  // deliberate — each 429 retry (ThrottledHttpFetch), each on-the-spot retry and each scraper backoff retry
  // re-hits the leaf as a distinct call, so every attempt is counted once; a circuit-breaker fast-fail never
  // reaches here and so isn't miscounted as a real attempt.
  //
  // ── Phase split ───────────────────────────────────────────────────────────
  // We build the SAME chain twice, once per call phase (see WorkerHttpMetrics.Phase),
  // differing ONLY at the innermost counter's `phase` label: `httpFetch` tags every
  // cinema-site call `scrape`, `enrichmentFetch` tags every third-party
  // metadata/rating/resolution call `enrich`. Both wrap ONE shared RealHttpFetch
  // leaf, so there is still one connection pool / cookie jar exactly as before —
  // the split is a labelling concern, not a second wire. The two chains own
  // independent per-host 429-gate / circuit-breaker state, which is fine: their
  // host sets are disjoint (cinema sites vs metadata APIs) bar Filmweb, whose
  // rating client and fallback-scraper client legitimately live on opposite phases.
  // They differ too in how a caller meets a host's pause (`hostWaitFor`): the scrape chain's callers park, the
  // enrich chain's come back later.
  // The TLS context (default CAs + the bundled Certum roots, see TlsTrust) every
  // client this wiring builds handshakes with — one per wiring, so they share its
  // session cache.
  lazy val tlsContext: javax.net.ssl.SSLContext = TlsTrust.newContext()

  // Built under `pacedWire`'s retry, which logs a GET's recoverable failure once for the call (GetFailures).
  protected def realHttpLeaf: HttpFetch = new RealHttpFetch(tls = tlsContext, getFailures = GetFailures.WarnedByRetryAbove)
  private lazy val sharedRealHttpLeaf: HttpFetch = realHttpLeaf
  // `protected`, not private: the archive-replay wiring rebuilds the enrich-phase
  // chain to hang its own cache OUTSIDE it (a cache hit must not be metered,
  // throttled or rate-limited — it never touches the wire).
  protected def phaseFetch(phase: String): HttpFetch =
    new HttpTelemetry(
      HttpWiring.pacedWire(
        new HttpTelemetry(sharedRealHttpLeaf,
          new OutcomeCounting(workerMetrics.httpMetrics.recorderFor(country.code, phase, cinemaScraperCatalog.scrapeHosts))),
        configuration, pacingFleet, pacingClock, pacingSleep, workerMetrics.httpBreakers.meterFor(country.code, phase),
        breakerListener(phase), breakerMemory(phase), Some(hostWaitFor(phase))),
      new UptimeSampling(uptimeMonitor, stopwatch, cinemaScraperCatalog.scrapeHosts))

  /** Where the `phase` chain's breaker keeps the hosts it saw fail and not answer, across a restart: this country's
   *  `http_unrecovered_hosts`, or nowhere without a database. A hermetic replay keeps nothing: a breaker state left
   *  by an earlier run is not in its recording. */
  protected def breakerMemory(phase: String): UnrecoveredHosts =
    mongoConnection.database.fold[UnrecoveredHosts](UnrecoveredHosts.none)(new MongoUnrecoveredHosts(_, phase))

  /** Who hears the `phase` chain's host breakers change state: the enrichment chain's, the identity questions waiting on
   *  a host that is back ([[identityHostTransition]]); the scrape chain's, nobody. */
  protected def breakerListener(phase: String): (String, HostCircuitBreakerHttpFetch.Transition) => Unit =
    if (phase == WorkerHttpMetrics.Phase.Enrich) identityHostTransition else (_, _) => ()

  /** How the chain's pacing layers wait out a host's slot. A real wait wherever a request can go
   *  out; a wiring whose leaf never sends one (a hermetic replay) keeps every pacing decision and
   *  skips only the wait. */
  protected def pacingSleep: Long => Unit = tools.Sleep.inMillis(sleep)

  /** How the `phase` chain's callers meet a host's pause -- its 429 gate, its per-process pace ([[HostWait]]):
   *  - `scrape`: PARKED. Its callers are scrapes mid-way through a listing, each on a virtual thread
   *    (`adaptiveTimeoutExecutor`, `ParallelDetailFetch`) under the scrape's own budget, which already bounds what a
   *    pause costs; turned back half-way, a listing would be cut short of the pages it had still to read.
   *  - `enrich`: DEFERRED past [[PacedHttpFetch.FleetHorizon]], as the fleet pace already is. Its callers are queue
   *    tasks on the pool's few platform threads (`TaskWorker`) and the identity model's bounded pools; a wait of seconds
   *    is waited out, a longer pause comes back as a [[tools.CircuitOpenException]] naming when, and the task defers to
   *    then (`TaskSettlement`) while the pool runs every other task. */
  protected def hostWaitFor(phase: String): HostWait =
    if (phase == WorkerHttpMetrics.Phase.Scrape) HostWait.parked(pacingSleep)
    else HostWait.deferredPast(PacedHttpFetch.FleetHorizon, pacingSleep)

  /** The time the chain's pacers, 429 gate and breaker measure their slots and windows in: the
   *  time requests actually go out in. The wiring's own clock in production; a harness whose
   *  clock is frozen but whose requests are real gives them the wall clock instead. */
  protected def pacingClock: java.time.Clock = clock

  /** The fleet-wide slots the chain's fleet pacer takes ([[fleetHostPace]]) — the one pacing decision that can refuse a
   *  request rather than wait for it. */
  protected def pacingFleet: FleetHostPace = fleetHostPace

  /** The fleet's shared host paces (`fleet_host_pace` in the fleet database): every country's worker holds a shared
   *  origin to one budget. Without the fleet database each worker paces itself alone. */
  lazy val fleetHostPace: FleetHostPace =
    fleetMongoConnection.database.fold[FleetHostPace](new InMemoryFleetHostPace)(new MongoFleetHostPace(_))

  // Cinema-site HTTP — every listing scrape, chunk scrape and per-film detail
  // fetch. The `scrape` phase; dominates volume and is what the scrape-health panel
  // isolates. The catalog + Multikino/biletyna proxy chains, ck105's Zyte route + detail cache all
  // draw from this fetch, so they all tally under `scrape`.
  lazy val httpFetch: HttpFetch =
    phaseFetch(WorkerHttpMetrics.Phase.Scrape)
  // Third-party metadata/rating/resolution APIs. The `enrich` phase; separated so
  // its by-design 404 slug-probing and API 429s don't blur the cinema-scrape
  // failure budget. Every rating/resolution client (below) draws from this fetch.
  lazy val enrichmentFetch: HttpFetch =
    phaseFetch(WorkerHttpMetrics.Phase.Enrich)

  // What the TMDB client draws from: `enrichmentFetch`, its answers normalized into the identity
  // model's TMDB store (`TmdbStore`) as they arrive wherever the model runs — the one place the
  // model's TMDB and IMDb answers are kept, whoever asked them (the pipeline's resolve, the lookup
  // fill, the model's live gap). Wrapped OUTSIDE the chain, so what is filed is what the
  // pipeline itself received — a replayed fixture, a remembered verdict or the wire.
  lazy val identityLookupFetch: HttpFetch =
    new services.lookupfill.NormalizingHttpFetch(enrichmentFetch, identityTmdbNormalizer)

  // ── External API clients ──────────────────────────────────────────────────
  // All draw from the `enrich` phase (the TMDB client through `identityLookupFetch`), apart from
  // the cinema-facing scrapers/resolvers which use `httpFetch`.
  lazy val tmdbClient: TmdbClient = tmdbClientOver(identityLookupFetch)
  /** The deployment's TMDB client (key, language) over `http` — the pipeline's over `identityLookupFetch`,
   *  and the identity model's lookups over the same chain (normalized into the TMDB store), so the two ask the same requests. */
  def tmdbClientOver(http: HttpFetch): TmdbClient =
    new HttpTmdbClient(http, apiKey = configuration.tmdbApiKey, language = country.language, bodies = tmdbJsonBodies)
  /** The TMDB bodies the identity store's normalizer and the clients over its fetch parse once between them. */
  lazy val tmdbJsonBodies: tools.JsonBodies = new tools.JsonBodies
  lazy val filmwebClient = new FilmwebClient(enrichmentFetch)
  lazy val imdbClient = new ImdbClient(enrichmentFetch)
  lazy val imdbSearch = new ImdbSearch(enrichmentFetch)
  lazy val metacriticClient = new MetacriticClient(enrichmentFetch)
  lazy val rottenTomatoesClient = new RottenTomatoesClient(enrichmentFetch)
  // OMDb (omdbapi.com) — feature-gated fallback for the three IMDb-keyed ratings.
  // The client itself no-ops (returns None, makes no HTTP call) when OMDB_API_KEY
  // is unset; `omdbBackfill` in the ratings block builds the refresher only when
  // the key is present.
  // `pacingClock`: its dead-key pause runs in the time requests go out in.
  // `omdbBudget`: the fleet's one daily OMDb budget, every country's requests counted together (OmdbBudget).
  lazy val omdbClient = new OMDbClient(enrichmentFetch, configuration.omdbApiKey, pacingClock, omdbBudget)
  /** OMDb's daily budget in the fleet database's `omdb_budget`. Without the fleet database -- a replay, a spec, a local
   *  run -- nothing is metered: a recording's OMDb answers are replayed, not spent, and a replay's pinned clock must
   *  not turn its bulk sweep's share into fewer lookups than prod made when it was recorded. */
  lazy val omdbBudget: OmdbBudget =
    fleetMongoConnection.database.fold[OmdbBudget](OmdbBudget.Unmetered)(new MongoOmdbBudget(_))
  // Letterboxd — an id-crosswalk resolution SOURCE (not a rating source): it
  // turns a known imdbId into the exact tmdbId (and vice versa) for the
  // arthouse/festival long tail TMDB's own indexes leave unmapped, by scraping
  // its film pages. Wired into `resolveTmdbId` (after TMDB /find) and
  // `ImdbIdResolver` (after Wikidata) as a last-resort fallback.
  lazy val letterboxdClient     = new LetterboxdClient(enrichmentFetch)
  lazy val letterboxdIdResolver = new LetterboxdIdResolver(letterboxdClient)
  lazy val wikidataClient = new WikidataClient(enrichmentFetch, configuration.wikidataUserAgent)
}

object HttpWiring {

  /** Everything between a caller and the wire that decides WHEN a request may go out: the fleet's shared
   *  pace, the 429 gate, the on-the-spot retry of a recoverable failure (`RetryingHttpFetch`), the host breaker and the
   *  per-host pace (`HostPolicies`), in the order the trait's
   *  notes explain. Both phase chains are this over their metered leaf; a process that sends requests
   *  with no worker around it (a convergence leg's `FillMissingFixtures`) is this over the bare one, so
   *  it asks every host exactly as politely as the worker does. */
  def pacedWire(leaf: HttpFetch, configuration: settings.ProcessConfiguration, fleetHostPace: FleetHostPace,
                clock: java.time.Clock, sleep: Long => Unit,
                breakerMeter: CircuitBreakerMeter = CircuitBreakerMeter.noop,
                breakerListener: (String, HostCircuitBreakerHttpFetch.Transition) => Unit = (_, _) => (),
                breakerMemory: UnrecoveredHosts = UnrecoveredHosts.none,
                waits: Option[HostWait] = None): HttpFetch = {
    // How callers meet a host's pause (`hostWaitFor`); a process with no task pool around it parks for it.
    val hostWait = waits.getOrElse(HostWait.parked(sleep))
    val pace = PacedHttpFetch.configuredInterval(configuration.hostPace)
    // The fleet's slot is turned back past its horizon only where a task pool can defer the request to it (`waits` given);
    // a process with none (a fill, a what-if) has nowhere to defer to, so a turned-back request would just fail: it parks.
    val fleetWait = waits.fold(hostWait)(_ => HostWait.deferredPast(PacedHttpFetch.FleetHorizon, sleep))
    new PacedHttpFetch(
      new ThrottledHttpFetch(
        // a timeout, a lost connection or a server error asked again on the spot, each try through the breaker
        new RetryingHttpFetch(
          new HostCircuitBreakerHttpFetch(
            PacedHttpFetch.perProcess(leaf, pace, clock = clock, hostWait = hostWait),
            meter = breakerMeter, clock = clock, onTransition = breakerListener, remembered = breakerMemory),
          sleep),
        paceFor = pace, clock = clock, hostWait = hostWait),
      fleetHostPace, PacedHttpFetch.configuredFleetInterval(configuration.hostPace),
      fleetWait, clock, paceName = "the fleet's pace")
  }
}
