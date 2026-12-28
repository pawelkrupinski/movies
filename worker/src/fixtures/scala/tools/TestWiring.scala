package tools

import services.tasks.WorkerId

import java.util.concurrent.atomic.AtomicReference
import services.venuepages.EnrichDetailsWork
import clients.{HttpTmdbClient, TmdbClient}
import models.{Cinema, City, CitySlug}
import modules.wiring.WorkerWiring
import services.MongoConnection
import services.events.EventBus
import models.DomainEvent
import services.freshness.{FreshnessStore, InMemoryFreshnessStore}
import services.resolution.{ResolutionCache, UnresolvedPolicy}
import services.tasks.{ChunkScrapeStore, InMemoryChunkScrapeStore, InMemoryTaskQueue, TaskQueue, TaskWorker}
import models.TaskType

import scala.concurrent.Await
import scala.concurrent.duration.*
import services.cinemas.pl.FilmwebCinemaId

/** Test seam over the worker's [[WorkerWiring]] composition root: pins a
 *  disabled Mongo, a stub TMDB key, and the full city catalogue so fixture
 *  replay and the coverage spec see every cinema. The serving-side seams
 *  (controllerComponents, materializer, environmentMode) are gone — the worker
 *  is a plain `def main` app, not Play, so they no longer exist to override. */
trait TestWiring extends WorkerWiring {
  /** Pinned: a no-match `TmdbAttempt` carries the time it was stamped, and the
   *  determinism specs compare whole records across arrival orders. */
  override lazy val clock: java.time.Clock = java.time.Clock.fixed(TestWiring.FixedInstant, java.time.ZoneOffset.UTC)

  /** Every chain PARKS for a host's pause, the enrich chain too: on the pinned clock a pause never ends, so a
   *  deferring chain would turn back each request after a recorded 429 that production retries once the pause is
   *  out, and a run's answers would hang on when a 429 came. A harness has no task pool to keep free. */
  override protected def hostWaitFor(phase: String): HostWait = HostWait.parked(pacingSleep)

  // Scrape every city in tests, independent of any KINOWO_SCRAPE_CITIES the
  // local/CI env might set, so the recorded fixtures and the coverage spec
  // always see the full catalogue. (Production defaults to its country's own
  // cities; the test wiring spans every country's.)
  override def scrapeCities: Set[CitySlug] = City.all.map(_.slug).toSet

  // Pin a DISABLED Mongo connection. Tests get their movie data from
  // `InMemoryMovieRepository` / fixtures and don't exercise the user repos, so a real
  // Mongo is never needed — but the production `fromEnv` would still CONNECT to
  // whatever `MONGODB_URI` the process carries. With a developer's
  // `flyctl proxy 27017` tunnel up, that hydrated real PRODUCTION enrichment
  // into otherwise-hermetic end-to-end specs, so a row's ratings differed
  // depending on whether the tunnel happened to be open — a flake that never
  // reproduced on CI (no tunnel there). Disabling it here makes every test
  // wiring deterministic regardless of the local environment.
  override lazy val mongoConnection: MongoConnection =
    new MongoConnection(settings.MongoConnectionSettings(None, settings.MongoDatabaseName("kinowo")), services.MongoRequirement.Optional)

  // NO PAID EGRESS, whatever environment the wiring was handed. A test wiring answers from
  // fixtures; an integration or e2e spec hands it the process's Env for its MONGODB_URI and
  // TMDB key, and that Env carries CI's secrets or whatever a developer launched it with — which is how a
  // replay could reach Zyte (billed per request) or the Decodo proxy without anyone asking.
  // No key means no Zyte leg on any route and no Odeon token; no shards means no proxy leg —
  // so every cinema-egress route collapses onto the wiring's own `httpFetch`.
  override protected def zyteApiKey: Option[settings.ZyteApiKey] = None
  override protected def residentialProxyShards: Option[IndexedSeq[HttpFetch]] = None
  override protected def residentialProxyProbe: Option[ProxyProbe] = None
  // A harness's breakers start with no host down: a host an earlier run's breaker left open is in no recording, and
  // would turn the next run's first request to it into a probe that run's own requests never made.
  override protected def breakerMemory(phase: String): UnrecoveredHosts = UnrecoveredHosts.none

  // Run the adaptive-timeout scrape inline on the calling thread, so the
  // order-determinism specs see no scrape thread to race. Fixture scrapes are
  // instant, so the timeout never fires here regardless — this just removes the
  // virtual thread production uses to make a real timeout interruptible.
  override protected lazy val adaptiveTimeoutExecutor: java.util.concurrent.ExecutorService =
    DaemonExecutors.directExecutor()

  // In-memory chunked-scrape coordination/store: Mongo is disabled in tests, and
  // the deterministic harness drives plan→chunk→reduce through this (and the
  // task-path specs need real coordination, not Mongo no-ops).
  override lazy val chunkScrapeStore: ChunkScrapeStore = new InMemoryChunkScrapeStore()

  // Passthrough resolution caches: the fixture harness proves the pipeline is a
  // pure function of the corpus, and a shared stateful cache (whose value for a
  // hint key is fixed by whichever row populates it first) would make a shuffled
  // re-enrich sweep order-dependent — exactly what `ScrapeOrderDeterminismSpec`
  // guards against. The caches' own behaviour is covered by their unit specs.
  override protected def resolutionCache(collection: String, unresolved: UnresolvedPolicy): ResolutionCache = ResolutionCache.passthrough

  // In-memory task queue + freshness store so the queue-driven wiring boots
  // without Mongo: the reapers and the detail enqueuers (when deferred detail is
  // on) write here harmlessly. The harness never runs the TaskWorker — it drives
  // enrichment synchronously (see `enrichRatingsSync` / `converge`) — so these
  // stay drained. METERED, as production's is, and counting re-asks: a fixpoint pass
  // (`FixpointPass`) sees a re-dispatch through `kinowo_worker_tasks_enqueued` and a
  // re-fetch of something already fresh through `reaskCountingQueue` — an unmetered queue
  // would make every enqueue invisible to it. A wiring with a real queue swaps only the
  // store underneath (`queueStore`), so it keeps both counts.
  protected def queueStore: TaskQueue = new InMemoryTaskQueue
  lazy val reaskCountingQueue = new ReaskCountingTaskQueue(queueStore, freshnessStore, {
    case TaskType.EnrichDetails                                    => Some(detailDueWindow)
    case rating if ReaskCountingTaskQueue.StampedTypes(rating)     => Some(ratingDueWindow)
    case _                                                         => None
  }, now = () => clock.instant())
  override lazy val taskQueue: TaskQueue = new services.tasks.MeteredTaskQueue(reaskCountingQueue, taskPipelineMetrics)
  override lazy val freshnessStore: FreshnessStore = new InMemoryFreshnessStore

  // The harness's detail handler announces its page reads (`VenueDetailRead`) to THIS buffer rather
  // than straight to the bus, and each detail pass flushes it only after EVERY detail in the pass has
  // merged, so no re-ask races the pass's other merges. Production publishes inline (no buffer).
  // Concurrent: the detail drain's claimants announce side by side (`drainQueue`).
  private val detailEventBuffer = new java.util.concurrent.ConcurrentLinkedQueue[DomainEvent]()
  private val detailCaptureBus: EventBus = new EventBus {
    def subscribe(handler: PartialFunction[DomainEvent, Unit]): Unit = ()
    def publish(event: DomainEvent): Unit = { detailEventBuffer.add(event); () }
  }
  override lazy val enrichDetailsHandler = new EnrichDetailsWork(detailEnrichersByGroup, detailSchedule,
    detailPageReader(detailCaptureBus),
    new services.venuepages.DetailRowLanding(movieCache, new services.venuepages.LandedPages(venuePageStore, country.language),
      screeningTokens), clock)
  // The fixture pipeline drives ONE `detailReaper.tick()` per pass and expects it
  // to enqueue the whole deferred-detail corpus (the prod per-tick cap would
  // truncate the snapshot). The cap is a prod burst-shedding lever, not a
  // correctness gate, so the fixture runs it uncapped.
  override def maxDetailEnqueuePerTick: settings.DetailMaxEnqueuePerTick = settings.DetailMaxEnqueuePerTick(Int.MaxValue)

  // No Filmweb fallback in tests: pin the id map empty so fixture replay never
  // resolves (one GET per Filmweb city) or fetches Filmweb live. Eligible scrapers
  // are still wrapped in SourceFallbackScraper, but with no id the fallback
  // short-circuits to the primary's real outcome — identical to pre-fallback
  // behaviour, so fixture snapshots are unaffected.
  override def filmwebFallbackIds: Map[Cinema, FilmwebCinemaId] = Map.empty
  // Nor Filmweb's venue programmes, for the same reason: the agreement stage reads none (what corrects a model
  // take by them, `agreement.Correction`, is the whole-corpus dump's to measure).
  override lazy val filmwebProgrammes: Option[services.cinemas.pl.FilmwebProgrammes] = None

  // Inject a stub TMDB API key so the test doesn't depend on a `TMDB_API_KEY`
  // env var. `TmdbClient.search` short-circuits to `None` when the key is
  // absent — without an override, every CI runner (and any local run without
  // TMDB_API_KEY) sees no TMDB resolution and no downstream enrichment at all.
  // The fixture replay doesn't need a real key (the URL's
  // `api_key` query parameter is stripped from the fixture fingerprint via
  // `FixtureTree.stableQueryFingerprint`), so any non-empty string works.
  override def tmdbClientOver(http: tools.HttpFetch): TmdbClient =
    new HttpTmdbClient(http, apiKey = Some(settings.TmdbApiKey("test-api-key")), bodies = tmdbJsonBodies)

  // Don't retry cinema scrapes in fixture replay: a missing fixture is permanent,
  // so backoff per fixture-less cinema just multiplies fixture-server boot time
  // (FixtureServerMain scrapes the whole 40+-city catalogue; the retry churn was
  // pushing boot past CI's 300s port-file ceiling → iOS/Android LocalServer
  // "never wrote a port file"). The ceiling clamps EVERY cinema's own
  // `maxFetchAttempts` down to a single no-retry attempt.
  override def scrapeAttemptCeiling: Int = 1

  /** Synchronously force one title all the way through the enrichment cascade:
   *  IMDb id recovery → the four `*Ratings.refreshOneSync` URL
   *  discovery + rating scrapes. Idempotent — safe to call after the bus-driven
   *  path; already-resolved rows re-hit the same URLs (so `RecordingHttpFetch`
   *  overwrites each fixture with byte-identical content). Test/tooling-only:
   *  the fixture recorder uses it as a belt-and-braces pass so no row is left
   *  half-enriched by an async retry that outlived the drain. */
  def fullySyncOne(title: String, year: Option[Int]): Unit = {
    for
      row <- movieService.get(title, year)
      _   <- row.tmdbId if row.imdbId.isEmpty
    do imdbIdRecovery.resolve(title, year, row.originalTitle.getOrElse(title))
    imdbRatings.refreshOneSync(title, year)
    rottenTomatoesRatings.refreshOneSync(title, year)
    metascoreRatings.refreshOneSync(title, year)
    // `auditOneSync`, not `refreshOneSync`: Filmweb resolves by a fuzzy
    // title/director SEARCH, so the bus-driven async pass — which runs against a
    // partially-merged row — can land (or miss) a different URL run-to-run.
    // `refreshOneSync` would then take the cheap rating-only path and PRESERVE
    // that order-dependent URL; the audit instead RE-resolves against the now
    // settled row and overwrites/drops it, so Filmweb is a pure function of the
    // final row like every IMDb-id-keyed source already is.
    filmwebRatings.auditOneSync(title, year)
  }

  /** The web's read seam over whatever read model this harness wired. Lives here
   *  rather than on one harness because every end-to-end shape — fixture replay
   *  and archive replay alike — has to be able to render through the SAME seam
   *  the web app serves from, not through the raw worker cache. */
  lazy val webReadModel = services.readmodel.WebReadModel.opened(readModelRepository, clock = clock, servingCountry = Some(country))

  /** Every venue whose scrape THREW inside [[cutoverTick]], as `venue: exception`,
   *  over the wiring's life. The tick carries on past a throwing venue, as production's
   *  scheduler does, so a venue that no longer lands at all reads exactly like one that
   *  landed and changed nothing. A harness whose corpus should land whole (the convergence
   *  legs) requires it empty. */
  val scrapeFailures = new java.util.concurrent.ConcurrentLinkedQueue[String]()

  /** The venues that threw in the most recent tick, and how many venues' OUTCOME has
   *  flipped between consecutive ticks (landed → threw or threw → landed). A venue with no
   *  recorded fixture throws on every tick, identically — that is the corpus, not churn —
   *  so `FixpointPass.ledger` counts the flips, never the repeats. */
  private val lastTickThrew = new AtomicReference[Option[Set[String]]](None)
  private val lastTickFlips = new AtomicReference[Set[String]](Set.empty)
  val scrapeOutcomeFlips = new java.util.concurrent.atomic.AtomicLong()
  def scrapeOutcomeFlipped: Set[String] = lastTickFlips.get

  /** A country's boot: every venue scraped into the listing intake through the production runner,
   *  then one identity projection and the enrichment it announces. */
  def bootCutover(): services.identityprojection.ProjectionTick = cutoverTick()

  /** One production tick of a CUT-OVER country — the boot is its first: every venue scraped into the
   *  listing intake through the production runner, then one identity projection and its enrichment. */
  def cutoverTick(): services.identityprojection.ProjectionTick = {
    val threw = java.util.concurrent.ConcurrentHashMap.newKeySet[String]()
    landCutover(cinemaScrapers) { failure =>
      scrapeFailures.add(failure); threw.add(failure.takeWhile(_ != ':')); ()
    }
    val now = { import scala.jdk.CollectionConverters.*; threw.asScala.toSet }
    lastTickFlips.set(lastTickThrew.get.fold(Set.empty[String])(before => (before diff now) ++ (now diff before)))
    scrapeOutcomeFlips.addAndGet(lastTickFlips.get.size.toLong)
    lastTickThrew.set(Some(now))
    projectIdentity()
  }

  /** Land each of `scrapers`' listings through the production runner into a CUT-OVER country's
   *  intake, `CutoverLandingThreads` venues at a time, as production's scrape pool lands them side by
   *  side; a venue whose scrape throws is handed to `failed` (`"<venue>: <exception>"`). A venue's
   *  landing reads and writes only that venue's intake state, and the projection after it reads the
   *  whole set, so the order they land in decides nothing — serially, a US walk was 4,462 venues of
   *  round-trips one after another, ~47 s of every tick. Submitted in `scrapers`' order. */
  def landCutover(scrapers: Seq[services.cinemas.common.CinemaScraper])(failed: String => Unit): Unit =
    BoundedParallel.foreach(s"cutover-landing-${country.code}", scrapers, TestWiring.CutoverLandingThreads) { scraper =>
      try { cinemaScrapeRunner.run(scraper); () }
      catch { case e: Exception => failed(s"${scraper.cinema.displayName}: $e") }
    }

  /** One identity projection of a cut-over country (of the corpus `whole`, or of what moved), then the enrichment it kicked (venue detail pages,
   *  IMDb-id recovery, ratings) worked to quiescence, as the detail reaper and the TaskWorker would. */
  def projectIdentity(whole: Boolean = false): services.identityprojection.ProjectionTick = {
    val projection = identityProjection
    // Each stage timed: a cut-over replay is this one call, and its log said only
    // how long the whole of it took, not whether the projection or the enrichment after it spent it.
    val scope = country.code
    val tick  = PhaseTimer.timed(scope, "  identityTick")(if whole then projection.tickWhole() else projection.tick())
    enrichAfterProjection(scope)
    // Production projects again whatever that enrichment moved — an IMDb year completing a yearless film's key — as
    // the cache tells its trigger (`MovieCache.onChanged`). Here it is done at once, never on a timer beside this one.
    Iterator.continually { val moved = movedByEnrichment.getAndSet(false); moved }.take(TestWiring.EnrichmentReprojections)
      .takeWhile(identity).foreach { _ =>
        PhaseTimer.timed(scope, "  identityTick")(projection.tick())
        enrichAfterProjection(scope)
      }
    tick
  }

  private def enrichAfterProjection(scope: String): Unit = {
    movedByEnrichment.set(false)
    // The venue pages of the films it wrote, enriched as a cut-over worker's detail reaper does: the
    // model reads them from the slots and re-asks each page the enrichment announces, so the next
    // projection decides with them.
    PhaseTimer.timed(scope, "  identityDetails")(enrichDetailsUntilQuiet())
    PhaseTimer.timed(scope, "  identityDrainServices")(drainServices())
    PhaseTimer.timed(scope, "  identityRatings")(enrichRatingsSync())
  }

  /** Whether a write other than the projection's moved a stored film since the last projection's enrichment began. */
  private lazy val movedByEnrichment = {
    val moved = new java.util.concurrent.atomic.AtomicBoolean(false)
    movieCache.onChanged(_ => moved.set(true))
    moved
  }

  // A projection that outwaits production's 10 minutes is refused, and the harness's first one is the whole corpus's
  // take-up: 256-364 s on a free runner, past 600 s on a saturated one (Identity model convergence run 1680: germany's
  // order-independence rows projected 0 films, `Vector() was empty`). It waits the take-up out; the suite's own step
  // timeout bounds it.
  override def identityModelTimeout: scala.concurrent.duration.FiniteDuration = TestWiring.ModelTimeout
  /** Every listing's version taken in as ready, as every replay takes it: a recording's answers are there already, and a
   *  question it holds none of is never answered in it (docs/design/identity-structural-fixes.md, fix 1). The gate's own
   *  specs drive it directly (IdentityModelServiceSpec). */
  override def identityModelReadiness(pages: services.identity.PageWait): services.identity.ListingReadiness =
    services.identity.ListingReadiness.Always

  // The harness projects by hand (`projectIdentity`): the trigger production runs on a timer never runs here.
  override protected lazy val identityProjectionTriggerScheduler: java.util.concurrent.ScheduledExecutorService =
    new tools.ManualScheduler(new tools.MutableClock(TestWiring.FixedInstant))

  /** The enrichment reaper's per-tick cap is a burst-shedding lever in production;
   *  a harness that drives ONE sweep to quiescence wants the whole corpus offered,
   *  exactly as `maxDetailEnqueuePerTick` already does for detail. */
  override def maxEnrichmentEnqueuePerTick: settings.EnrichmentMaxEnqueuePerTick = settings.EnrichmentMaxEnqueuePerTick(Int.MaxValue)

  /**
   * Refresh every film's ratings by DRIVING PRODUCTION'S OWN PATH: the enrichment
   * reaper enqueues, the real `RatingWork`s work the queue.
   *
   * This used to walk the corpus itself and call each refresher directly, and every
   * rule it restated along the way drifted from the one production actually uses:
   *
   *  - eligibility. It gated all four sources on `tmdbId`, while `RatingSources` makes
   *    IMDb eligible on an `imdbId` alone and Filmweb on `tmdbId OR filmwebUrl` —
   *    the latter deliberately, "because it can RESOLVE its tmdbId via
   *    Filmweb→Wikidata". The tmdbId-less row that route exists for was the one row
   *    the sweep never walked, and 21 of the 25 films production identifies and the
   *    replay does not carry a Filmweb slot.
   *  - the country gate. Filmweb ran for Germany and the UK, which production holds no
   *    Filmweb data for at all, inventing 972 and 1293 ratings.
   *  - failure isolation. One `try` wrapped all four, so the first to throw skipped
   *    every source after it and coverage depended on a source's POSITION in a list.
   *
   * None of those can be got wrong here, because none of them is stated here. The
   * reaper owns eligibility (through `RatingEnqueuer` → `RatingSources`), the handler
   * list owns the country gate (Filmweb is only in `ratingHandlers` where
   * `filmwebEnabled`), and one task per source owns the isolation. The harness supplies
   * only what production gets from its clock: repetition until quiescent.
   */
  def enrichRatingsSync(): Unit = try {
    UntilQuiet(s"[${country.code}] the rating phase", UntilQuiet.MaxRatingRounds) { round =>
      // `enrichmentReaper.tick` is `private[tasks]`, so the harness supplies the walk
      // the reaper would have done and hands each row to the SAME enqueuer the reaper
      // uses. Eligibility, the due window and the dedup keys all stay where production
      // keeps them — this only decides WHEN, which is the one thing a harness with no
      // clock has to.
      movieCache.snapshot()
        .sortBy(row => (row.title, row.year.map(_.toString).getOrElse("")))
        .foreach(row => movieService.enqueueRatingsFor(row.title, row.year))
      val done = drainRatingQueueOnce()
      if done > 0 then println(s"[${country.code}] rating round $round: $done task(s)")
      done
    }
    ()
  } catch {
    // WHICH tasks keep coming back, and what their handler made of them: "297 unit(s) of work" alone
    // could not say whether the enqueuer or the handler was wrong about a film being due.
    case e: IllegalStateException =>
      val round   = { import scala.jdk.CollectionConverters.*; lastRatingRound.asScala.toSeq }
      val tallied = round.groupMapReduce { case (task, outcome) => s"${task.taskType} → $outcome" }(_ => 1)(_ + _)
        .toSeq.sortBy(-_._2).map { case (kind, n) => s"  $n × $kind" }
      val sample  = round.take(10).map { case (task, outcome) => s"  ${task.taskType} ${task.dedupKey} → $outcome" }
      throw new IllegalStateException((Seq(e.getMessage, "the last round's tasks, by handler outcome:") ++ tallied ++
        Seq("e.g.") ++ sample).mkString("\n"), e)
  }

  /** The last rating round's tasks and what their handler returned (or threw), for the report a
   *  rating phase that never goes quiet fails with. */
  private val lastRatingRound = new java.util.concurrent.ConcurrentLinkedQueue[(services.tasks.Task, String)]()

  private lazy val ratingHandlerByType = ratingHandlers.map(h => h.taskType -> h).toMap

  /** How many claimants the queue drains run — production's own pool size, read off
   *  the SAME `backgroundBudget` that caps every other background consumer.
   *
   *  Derived rather than declared, so it cannot drift from the lever callers already
   *  use. The convergence suite's order-independence passes and the determinism specs
   *  swap in a `SameThreadExecutionBudget` to leave their seeded shuffle as the only
   *  nondeterminism; that budget reports 1, so those drains stay strictly serial with
   *  nothing extra to remember. Everything else gets the real budget's cap. An unbounded budget (`<= 0`) means "no cap", which is not a
   *  usable claimant count, so the pool default stands in. */
  private[tools] def drainClaimants: Int =
    backgroundBudget.maxConcurrent match {
      case bounded if bounded > 0 => bounded
      case _                      => TaskWorker.DefaultPoolSize
    }

  /**
   * Work every claimable rating task through the REAL handlers — the synchronous
   * stand-in for the prod `TaskWorker`. A non-rating task is completed and dropped so
   * it cannot spin this drain.
   *
   * A POOL, exactly as `TaskWorker` runs one. This claimed a single task at a time for
   * its whole life, which made the harness strictly slower than the thing it stands in
   * for, and it dominated the convergence legs: Poland's `enrichRatings` phase was
   * 1,615s of a 2,201s boot, while 85% of its enrichment calls were free fixture
   * replays — so nearly all of it was a serial tail of network round-trips production
   * would have overlapped four ways.
   *
   * Concurrency is safe here for the same reason it is safe in production: `claim` is
   * atomic per task, so N claimants partition the queue rather than racing for a row,
   * and the handlers are the same ones four prod threads already run side by side.
   *
   * A claimant that finds the queue momentarily empty simply stops; the round loop in
   * [[enrichRatingsSync]] re-offers the corpus and drains again, so work another
   * claimant enqueued mid-round is picked up on the next one rather than lost.
   */
  private def drainRatingQueueOnce(): Int = {
    lastRatingRound.clear()
    val handled = new java.util.concurrent.atomic.AtomicInteger(0)
    drainQueue("rating-sync") { task =>
      ratingHandlerByType.get(task.taskType).map { h =>
        try { lastRatingRound.add(task -> h.handle(task).toString); handled.incrementAndGet(); () }
        catch { case e: Exception => lastRatingRound.add(task -> s"threw ${e.getClass.getSimpleName}: ${e.getMessage}"); () }
      }.isDefined
    }
    handled.get()
  }

  /** Every claimable task through `handle`, on [[drainClaimants]] claimants side by side — the
   *  synchronous stand-in for production's `TaskWorker` pool, each task completed once handled. A
   *  claimant that finds the queue momentarily empty stops; the caller's round loop drains again.
   *
   *  `handle` answers whether the task was this drain's to work. One it is not, but another drain works ([[drainedTypes]]:
   *  a rating task the detail drain claims), is queued again once the claimants stop, for that drain, as production's
   *  `TaskWorker` hands every task to its own handler: completed unworked, the rating tasks a projection's writes re-ask
   *  were lost before the rating drain ran (Verify scrape recording #111). A task no drain here works is completed, as
   *  before: queued again it would only come back on every pass.
   *
   *  The detail drain claimed one task at a time on one thread until 2026-10-07: every US pass worked
   *  its few thousand detail tasks as serial round trips, ~23 s of each of the leg's six projections
   *  at under one core (run 37563035752). Under a `SameThreadExecutionBudget` this is one claimant, so
   *  a determinism spec's drains stay strictly serial. */
  private[tools] def drainQueue(workerPrefix: String)(handle: services.tasks.Task => Boolean): Unit = {
    // What a claimant threw, rethrown once every claimant has stopped: its thread would otherwise end alone, the join
    // return as if the queue were drained, and its task stay leased on the frozen clock for ever.
    val failure   = new java.util.concurrent.atomic.AtomicReference[Throwable]()
    val others    = new java.util.concurrent.ConcurrentLinkedQueue[services.tasks.Task]()
    val claimants = (0 until drainClaimants).map { i =>
      val workerId = WorkerId(s"$workerPrefix-$i")
      DedicatedThreads.future(
          AnyThrowable.captured(Iterator.continually(taskQueue.claim(workerId, 5.minutes, clock.instant().plus(TestWiring.DrainHorizon)))
            .takeWhile(_ => failure.get == null).takeWhile(_.isDefined).flatten
            .foreach { task => if !handle(task) then others.add(task); taskQueue.complete(task.id, workerId) })
            .left.foreach(t => failure.compareAndSet(null, t): Unit))
    }
    claimants.foreach(Await.result(_, Duration.Inf))
    Option(failure.get).foreach(t => throw t)
    others.removeIf(task => !drainedTypes(task.taskType))
    requeue(others)
  }

  /** The task types a harness drain works: the detail pass's and the rating phase's. */
  private lazy val drainedTypes: Set[TaskType] = ratingHandlerByType.keySet ++ Set(TaskType.EnrichDetails, TaskType.ReadVenuePage)

  /** `tasks` queued again as they were, stamped now. */
  private def requeue(tasks: java.util.Collection[services.tasks.Task]): Unit =
    tasks.forEach(task => { taskQueue.enqueue(task.taskType, task.dedupKey, task.payload, submittedAt = clock.instant()); () })

  /** One detail pass — the reaper's tick (capped at its `maxEnqueuePerTick`) and the tasks it
   *  enqueued worked — answering how many it enqueued. */
  private def enrichDetailsOnce(): Int = {
    val enqueued = detailReaper.tick().added
    // A handler that asks for its task again (`Reschedule`: a page venue_pages did not take) has it queued for the
    // next pass, as production's TaskWorker returns it to waiting — never worked again within this pass.
    val again = new java.util.concurrent.ConcurrentLinkedQueue[services.tasks.Task]()
    drainQueue("detail-sync") { task =>
      // The page reads a cut-over model asked for its waiting listings run beside the film rows'.
      val handler =
        if task.taskType == TaskType.EnrichDetails then Some(enrichDetailsHandler)
        else if task.taskType == TaskType.ReadVenuePage then Some(readVenuePageHandler)
        else None
      handler.foreach(h => scala.util.Try(h.handle(task)).toOption.collect { case _: services.tasks.HandlerOutcome.Reschedule => again.add(task) })
      handler.isDefined
    }
    requeue(again)
    // Every detail has merged; now announce the pages read, against a fully-settled cache.
    Iterator.continually(detailEventBuffer.poll()).takeWhile(_ != null).foreach(eventBus.publish)
    enqueued + again.size
  }

  /** Detail passes until they stop making progress — what production's reaper reaches over its
   *  ticks, as each is capped. A page whose fetch FAILED is left unstamped and due again (production
   *  retries it every tick), so the passes settle on those, not on zero: the last pass is the one
   *  that enqueued no fewer than the one before it. Bounded like the rating phase. */
  def enrichDetailsUntilQuiet(): Unit = {
    var previous = Int.MaxValue
    UntilQuiet(s"[${country.code}] the detail phase", UntilQuiet.MaxRatingRounds) { _ =>
      val enqueued = enrichDetailsOnce()
      val progress = if enqueued < previous then enqueued else 0
      previous = enqueued
      progress
    }
    ()
  }

  def quiesce(drainables: Drainable*): Unit =
    drainables.foreach(_.drain())

  /** Drain the enrichment worker pools so every `ImdbIdMissing` published during
   *  the scrape (and the id write-backs it drives) is processed end to end, in the
   *  wiring's `cascadeDrainOrder` (producer→consumer). Production shutdown no longer
   *  reads it: `managedResources` stops every service newest first.
   *
   *  DRAIN, not `stop()`. This is called once per projection — and `stop()` shuts
   *  the executors down for good. So the very first call ended the id-recovery
   *  pool, and every `ImdbIdMissing` published afterwards (`announceResolvedNewMovie`,
   *  which is where a `tmdbNoMatch` newcomer asks for an id) was submitted to a
   *  dead pool and dropped. Poland's
   *  leg logged zero event-driven recoveries as a result, and the bare-title long
   *  tail prod identifies through IMDb — "Stop Making Sense", "Złoto", "La La
   *  Land", 42 films in all — came out unresolved.
 */
  def drainServices(): Unit =
    quiesce(cascadeDrainOrder*)
}

object TestWiring {
  /** How long a harness projection waits on the model: past any take-up a starved runner can take, inside every suite's
   *  step timeout. */
  val ModelTimeout: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.Duration(2, "hours")

  /** The instant every harness clock starts at. */
  val FixedInstant: java.time.Instant = java.time.Instant.parse("2026-06-08T12:00:00Z")

  /** How far past the harness clock a drain claims: a drain stands in for time passing until the queue is empty, so
   *  every task held back by a `notBefore` (a spaced chunk, a re-check, a backoff) is due to it. The drain used to
   *  claim at the wall clock, which gave the same answer only because the wall clock was months past [[FixedInstant]]. */
  val DrainHorizon: java.time.Duration = java.time.Duration.ofDays(3650)

  /** The most projections one `projectIdentity` runs again after its enrichment moved stored films: an enrichment of what
   *  a projection wrote moves less each round, and settles in one or two. */
  val EnrichmentReprojections = 4

  /** How many venues a cut-over scrape walk lands at once ([[TestWiring.landCutover]]): each landing
   *  waits on a few Mongo round-trips, so the walk is bound by how many are in flight, not by a
   *  runner's four cores. */
  val CutoverLandingThreads = 8
}
