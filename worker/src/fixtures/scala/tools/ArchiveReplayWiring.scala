package tools

import clients.{HttpTmdbClient, TmdbClient}
import models.{Cinema, CinemaMovie, Country}
import modules.wiring.WorkerWiring
import services.cinemas.common.{CinemaScraper, PreScrapedCinemaScraper}
import services.readmodel.{ReadModelReader, ReadModelWriter}
import services.scrapes.ScrapeArchiveRepository

/**
 * Replays a country's pipeline from ARCHIVED scrape data rather than from
 * recorded HTTP — the `cinema_scrapes` collection is read back and each row
 * becomes a `PreScrapedCinemaScraper`, so the corpus enters through exactly the
 * seam a chunked scrape's reduced result already uses.
 *
 * This is the wiring the per-country convergence specs run on, and it is the
 * first consumer of the archive: a country whose HTTP fixtures don't exist
 * (every country but Poland) can still be driven end to end.
 *
 * `WorkerWiring` takes its country as a constructor argument and `TestWiring` is
 * a trait, so a trait alone could never supply one — hence a class that extends
 * the composition root directly and mixes the test seams in on top. That is the
 * whole reason this type exists rather than a `FixtureTestWiring` subclass.
 */
open class ArchiveReplayWiring(
  replayCountry:    Country,
  archive:          ScrapeArchiveRepository,
  enrichmentCache:  Option[EnrichmentCache],
  // REQUIRED, and always a real database. There is no in-memory storage to default
  // to any more: a fixpoint proved over a map says nothing about codecs, paged scans
  // or a transactional staging fold, and every one of those has shipped a bug here.
  storage:          ConvergenceStorage,
  // The tree both chains replay from and record into, under `test/resources/fixtures/`
  // (or KINOWO_FIXTURE_ROOT). Handed in — the suite resolves it ONCE through
  // [[ArchiveReplayWiring.fixtureDirectory]] — so the two chains, the cache that lives
  // beside it and the freshness prune can never be looking at different directories, and
  // a spec points a wiring at a scratch tree without touching the process's properties.
  // A constructor parameter rather than a member for a second reason: `WorkerWiring`'s own
  // initialisation forces `httpFetch`, which is this subclass's override, which reads it —
  // a parameter is already set by then, where a strict `val` would still be `null` and bind
  // both chains to `test/resources/fixtures/null`.
  fixtureDirectory: String,
  // The directory that tree lives under — the repository's own unless the suite's root
  // resolved another (KINOWO_FIXTURE_ROOT, through `FixtureRoot.fromEnv`).
  fixtureRoot:      settings.FixtureRoot,
  // Some(...) makes the run HERMETIC: the wire itself is replaced (see `realHttpLeaf`),
  // so nothing the recorded tree and remembered verdicts cannot answer is fetched, and
  // every such request is named here instead. None is the RECORDING run, which fills
  // those gaps live and writes them down for the hermetic runs that follow.
  hermetic:         Option[MissingFixtures] = None,
  // The suite's configuration — the process's for a convergence leg, which is where TMDB's
  // key comes from; an empty one for a unit spec. Handed in: the wiring never asks the process.
  environment:      Env = Env.of(),
  // A gap-fill leg's passes, given one live answer per request between them ([[SharedLiveAnswers]]).
  sharedLive:       Option[SharedLiveAnswers] = None,
  // Where the TMDB bodies the identity store's normalizer and the client read are parsed — one
  // [[SharedJsonBodies]] for every pass of an order-independence replay, so each body is parsed once
  // between them rather than once per pass; production's per-thread handoff otherwise.
  tmdbBodies:       JsonBodies = new JsonBodies
) extends WorkerWiring(replayCountry, env = environment) with TestWiring with RecordedWorld {
  // A convergence leg replays a recording: it writes no identity history (IdentityHistory.Override.Unwritten).
  override protected def identityHistoryOverrides: Set[services.tmdb.IdentityHistory.Override] =
    Set(services.tmdb.IdentityHistory.Override.Unwritten)

  // The question memory's reads are RecordedWorld's (R1): no convergence leg runs a TaskWorker to ask a question again,
  // so through production's memory every take waiting on one would show no film for good (Identity model convergence
  // #1687 for the hermetic legs; Record scrape fixtures #232/#233 for the recording runs, which ask every gap live once).

  private def live(fetch: HttpFetch): HttpFetch = sharedLive.fold(fetch)(_.over(fetch))

  /** A replay reads a Flicks page from its recording (the film-page cache over the recording chain), not from the pages
   *  a worker has stored: whichever venue of its roster reads Flicks. */
  override protected def identityFlicksPages: HttpFetch = cinemaScraperCatalog.flicksFilmPages

  // A wiring that reaches the real wire counts toward the run's report of what it asked each service (CiHttpCalls);
  // a hermetic one's "requests" are refusals its own leaf names, not calls.
  if hermetic.isEmpty then CiHttpCalls.track(workerMetrics.httpMetrics)

  /** The one seam a hermetic run changes. Every chain above the wire — fixtures first,
   *  remembered verdicts, recorder, throttles, breakers — is built exactly as the
   *  recording run builds it, so the two can only differ in whether a request that
   *  falls through all of them reaches the network. */
  override protected def realHttpLeaf: HttpFetch =
    hermetic.fold(MissingFixtureFill.route(recordingWire, recordingProxy))(
      new HermeticHttpLeaf(_))

  /** The real wire a RECORDING asks first. */
  protected def recordingWire: HttpFetch = super.realHttpLeaf

  /** Where a RECORDING asks again what the origin refused the runner's own address — the residential proxy production
   *  reaches those origins over, built from the credentials the wiring was handed, over the same route the fill takes
   *  ([[MissingFixtureFill.route]]). Cineworld's detail API answers every GitHub-hosted runner 403, so without it the UK
   *  recording held no Cineworld detail page at all (run 38355584482). Not `residentialProxyShards`, which
   *  `TestWiring` refuses: that would put the proxy FIRST on the cinema routes, paying for what the wire answers. A
   *  hermetic run asks no wire, so builds none. */
  protected lazy val recordingProxy: Option[HttpFetch] =
    if hermetic.isDefined then None else MissingFixtureFill.residentialProxy(configuration, tlsContext)

  /** Over a hermetic leaf no request goes out, so a paced host's slot guards nothing: the pacing
   *  layers still claim their slots and decide as production does — the fleet's aside ([[pacingFleet]]) — and only the
   *  wait is skipped.
   *  Waited out, a page the tree lacks — asked again on every listing that names it — slept 251 s
   *  of a US boot in Flicks' 200 ms slots (run 37546591704). */
  override protected def pacingSleep: Long => Unit =
    if hermetic.isDefined then _ => () else super.pacingSleep

  /** A RECORDING's requests go out over real time, so its pacers measure slots in it. On the
   *  harness's frozen clock no slot ever came round: the k-th request to a paced host waited k
   *  slots, and the first recording to fetch Flicks' film pages sat in that wait at 0% CPU until
   *  its step ceilings (run 37562532213). A hermetic replay keeps the frozen clock: its waits are
   *  skipped, and its pacing decisions stay independent of how fast the runner is. */
  override protected def pacingClock: java.time.Clock =
    if hermetic.isDefined then super.pacingClock else java.time.Clock.systemUTC()

  /** Over a hermetic leaf no request goes out, so no fleet slot is taken: the fleet pacer refuses a request whose slot is
   *  past its horizon, and on the frozen clock no slot ever came round, so from Wikidata's fifth request on it answered
   *  "circuit open" above the leaf, and the leg named none of the lookups its tree lacked (run 37656742608). */
  override protected def pacingFleet: FleetHostPace =
    if hermetic.isDefined then ArchiveReplayWiring.UnpacedFleet else super.pacingFleet

  /** Over a hermetic leaf a retried IMDb-id lookup is answered exactly as its first ask was, so retrying it only made the
   *  outcome hang on the wall clock: a retry fired 30 s or more later, and a pass snapshotted before it landed held no
   *  imdbId where a pass snapshotted after held one (Verify scrape recording #2245). Concluded in the pass instead. */
  override protected def imdbIdFailedLookups: services.enrichment.FailedLookups =
    if hermetic.isEmpty then services.enrichment.FailedLookups.Retried else services.enrichment.FailedLookups.Abandoned

  /** A replay or a recording spends no part of prod's OMDb day ([[services.enrichment.OmdbBudget]]): a hermetic leaf
   *  asks no wire, and a recording asks with CI's own key. Metered, a run's frozen clock would also set how much of
   *  the day its bulk sweep may use, and the takes would move with the hour the clock was pinned to. */
  override lazy val omdbBudget: services.enrichment.OmdbBudget = services.enrichment.OmdbBudget.Unmetered

  /**
   * The scrape side: recorded DETAIL pages first, live behind them, and whatever the
   * live leg fetched written back into the same tree.
   *
   * It used to be a fetch that refused every call, on the grounds that every listing comes
   * from the archive so a scraper reaching for HTTP is a bug. The listing half of that
   * still holds and is enforced by construction: `cinemaScrapers` is replaced with
   * `PreScrapedCinemaScraper`, so no scraper's fetch is ever called. What the catalogue
   * DOES do here is per-film detail — 25 Polish cinema clients implement `DetailEnricher`
   * — and refusing that was quietly costing the suite its enrichment.
   *
   * Polish listings carry a title and showtimes and nothing else; the year, director,
   * synopsis and poster live on a per-film detail page, and `StagingSteps.detailReady`
   * gates TMDB resolution on that fetch precisely because it supplies the hints
   * resolution needs. With the fetch refused, rows reached TMDB yearless, fell to the
   * tier that demands an exact title match, and `Amadeusz` never matched `Amadeus`:
   * Poland resolved 36% against prod's 78%, while Germany — whose listings are
   * self-sufficient and whose clients implement no enricher at all — sat at 96% on the
   * same code.
   *
   * Same tree as the enrichment fixtures, because cinema hosts cannot collide with
   * TMDB/IMDb/RT ones and one artifact is easier to keep honest than two. `strict = true`
   * for the same reason it is there: a synthesised empty answer would be
   * indistinguishable from a real one and the live leg would never be reached.
   *
   * The live leg goes through the SAME remembered-verdict cache as enrichment. A detail
   * page that answered nothing — Cineworld's box-office API answers a runner 403 — left no
   * response for the recorder to write, so the tree could never say what the recording
   * run saw for it, and a hermetic replay of the UK sample stopped on exactly that request.
   * Remembered, it replays the way it failed.
   */
  override lazy val httpFetch: HttpFetch =
    ArchiveReplayWiring.recordedChain(fixtureDirectory, fixtureRoot, enrichmentCache,
      live(phaseFetch(services.metrics.worker.WorkerHttpMetrics.Phase.Scrape)), "detail-fixtures", "detail-live",
      replayedFailure = hermetic.fold[CachingEnrichmentFetch.Replayed => Unit](_ => ())(MissingFixtures.listingPassingFailures),
      keepsExpiredOnFailure = hermetic.isEmpty)
  // Every cinema-egress route (Multikino, biletyna, ck105's Zyte, Flicks, Vue, Odeon) is this chain
  // too, with no override of its own: `TestWiring` refuses their paid legs, and a route with
  // neither a proxy nor a Zyte leg IS its direct leg.

  /**
   * On-disk enrichment fixtures FIRST, live behind them, and whatever the live leg
   * fetched recorded on the way through.
   *
   * The leg replays every answer already recorded in the tree — no Mongo, no tunnel, no
   * third-party call — and only genuinely new URLs reach the live chain. Those are then
   * written into the same tree, so a run both consumes and extends the corpus and a
   * partial fixture set converges on a complete one instead of having to be recorded in
   * one perfect pass. An ABSENT tree is just the empty case of that: every URL is new,
   * every answer is recorded, and the next run starts warm. It is not a mode.
   *
   * Three details are load-bearing, and each was a bug first:
   *
   *  - `strict = true`. `FakeHttpFetch` normally SYNTHESISES an empty TMDB search
   *    result on a miss so a client falls through to its next strategy. Behind a
   *    fallback that is indistinguishable from success, so the live leg would never
   *    be reached and every unrecorded query would resolve to nothing — the
   *    "everything is tmdbNoMatch" failure, arriving via the replay layer.
   *  - `foldYear = false` on BOTH sides. The default key folds `year` away, which is
   *    right for cinema scrapes and wrong here: `?query=Cicha+noc&year=2026` returns
   *    0 results where the yearless form returns 16, and `TmdbClient` depends on
   *    exactly that difference.
   *  - The recorder wraps ONLY the live leg. Wrapping the whole chain wrote every
   *    fixture HIT straight back to disk byte-identically — `RecordingHttpFetch` writes
   *    on every call — so a fully recorded corpus still paid a disk write per URL per
   *    pass, and the order-independence test runs four enrichment sweeps over the same
   *    films. Only a live fetch has anything new to record. (`RecordingHttpFetch`'s own
   *    doc argues for wrapping a whole chain, but that is about the proxy-routed SCRAPE
   *    chain, where an inner leg fetches through its own client and would otherwise
   *    bypass the recorder. There is no such leg here.)
   */
  override lazy val enrichmentFetch: HttpFetch =
    // Named for what it IS. Labelled "live", every cached 404 was reported as
    // `live: HTTP 404`, so a run answering entirely from remembered verdicts looked
    // exactly like one re-fetching every one of them.
    ArchiveReplayWiring.recordedChain(fixtureDirectory, fixtureRoot, enrichmentCache,
      live(phaseFetch(services.metrics.worker.WorkerHttpMetrics.Phase.Enrich)), "enrichment-fixtures", "remembered-or-live",
      replayedFailure = hermetic.fold[CachingEnrichmentFetch.Replayed => Unit](_ => ())(MissingFixtures.listingPassingFailures),
      keepsExpiredOnFailure = hermetic.isEmpty)

  /** The real key and the country's own language — the enrichment is meant to be the one
   *  production would do. Overridden because `TestWiring` pins a stub key and the DEFAULT
   *  language, and a replay canonicalising against the wrong locale is a divergence the
   *  suite would report as a pipeline bug.
   *
   *  There was a second, keyless branch here for the case where enrichment had nowhere to
   *  ask, gated on `enrichmentCache.isDefined`. It outlived the condition it described —
   *  the fixture tree became a source in its own right — and the drift was invisible,
   *  because `search` is `authHeader.flatMap` and a keyless client returns `None` without
   *  ever reaching the fetch: a leg with 6,906 recorded fixtures and no cache resolved 0
   *  of 892 films in 55 seconds, all three specs GREEN over a corpus with no metadata in
   *  it. There is no "nowhere to ask" any more, so there is no branch to drift. */
  override def tmdbClientOver(http: HttpFetch): TmdbClient =
    new HttpTmdbClient(http, apiKey = configuration.tmdbApiKey, language = country.language, bodies = tmdbJsonBodies)

  override lazy val tmdbJsonBodies: JsonBodies = tmdbBodies

  /** No identity traces. They are diagnostics (`identity_traces`) — nothing a replay asserts
   *  reads them, nor does the resolver — yet a cut-over replay built one per listing on every resolve
   *  (each listing's fired title rules, regexes over ~100k US listings) and bulk-wrote them into the
   *  same Mongo the projection writes its films to: 10% of a US order-independence replay's CPU, and
   *  writes that timed out at 60 s (run 37064062391). `MongoIdentityTraceStoreIntegrationSpec` covers
   *  the writer itself. */
  override protected lazy val identityTraces: services.identity.IdentityTraceStore = services.identity.IdentityTraceStore.Discard

  /** The TMDB and IMDb answers the replay files and reads (`tmdb_films`, `tmdb_queries`, `tmdb_people`, the question
   *  markers) held in memory, as their BSON bytes (`InMemoryTmdbDocuments`), not in the run's Mongo. Every rule over
   *  them is [[services.tmdb.TmdbStore]]'s, above the seam, and the two stores pass one contract
   *  (`TmdbDocumentRetentionBehaviour`: `TmdbDocumentsSpec`, `MongoTmdbDocumentsIntegrationSpec`). Over Mongo they
   *  were the replay's largest read cost: ~150k reads and writes of `tmdb_films` and ~160k reads of `tmdb_queries`,
   *  ~100 s of mongod beside the JVM on Germany's 4-core row, with the driver in 23% of the suite's CPU samples (JFR,
   *  run 41438546199). The history the worker files every answer into is kept. Their heap: the United States' row
   *  peaked at 8.63 of its 10 GB with them (8.04-8.10 before; run 41964526286), so a pinned US recording ~15% larger
   *  than 573 would need the heap raised or these answers bounded. */
  override protected lazy val identityTmdbLayer: services.tmdb.IdentityTmdbLayer =
    new services.tmdb.IdentityTmdbLayer(None, clock, identityHistory, configuration.commit.value,
      recordedTmdbAnswers.fold[services.tmdb.TmdbDocuments & services.tmdb.TmdbDocumentRetention](
        new services.tmdb.InMemoryTmdbDocuments)(new ProdLookupInputs.Held(_)))

  /** The recording's capture of prod's TMDB store as prod's model read it ([[ProdLookupInputs]]): the answers the model
   *  reads first, prod's wherever prod held one, so the replay's model weighs what prod's weighed — never the tree's
   *  answer to the same question, asked at another moment. None unless the replay names its recording's (the convergence
   *  rows replaying one), and a store as empty as before for a recording made before the capture. Read as a def, as
   *  [[recordedRetained]] is. */
  def recordedTmdbAnswers: Option[ProdLookupInputs.Captured] = None

  // Production's storage SHAPE either way — showtimes in `screenings`, slots in
  // `movie_slots`, neither inlined on the `movies` row. A fake that inlined everything
  // would carry showtimes across a rename for free, and a merge is a rename, so it
  // could not express the bug. Which IMPLEMENTATION sits behind that shape is the
  // storage's choice, so the same assertions run over memory and over Mongo.
  override lazy val screeningsRepository = storage.screenings
  override lazy val slotsRepository      = storage.slots
  override lazy val movieRepository      = storage.movies
  override lazy val readModelRepository: ReadModelReader & ReadModelWriter = storage.readModel

  // `TestWiring` pins the connection disabled; with a real database it must follow the storage.
  override lazy val mongoConnection      = storage.connection

  // The collections production keeps BESIDE the pipeline's own state. None of them is
  // what an assertion reads, which is why they were the easiest things to leave faked —
  // and why leaving them faked narrowed the claim without looking as though it did: a
  // settle that enqueues a task, stamps freshness, coordinates a chunk or records an
  // OMDb attempt does real writes in production and none at all against a fake.
  //
  // The queue goes behind production's dedup cache too (`TaskQueueWiring.taskDedupCache`): a
  // re-enqueue of a key this wiring queued and has not completed is answered `Duplicate` from
  // memory, as production answers it, instead of a write round trip Mongo also answers
  // `Duplicate`. Without it the harness paid what production never does — the staging reaper
  // re-enqueues every venue still owing a film's detail each time one venue's lands, O(venues²)
  // per wide release, ~45% of a UK replay's staging drain (2026-10-03).
  override protected def queueStore      = new services.tasks.CachingTaskQueue(storage.tasks)
  override lazy val freshnessStore       = storage.freshness
  override lazy val chunkScrapeStore     = storage.chunkScrape
  override lazy val omdbAttemptStore     = storage.omdbAttempt

  // The ONE store deliberately left faked on BOTH paths, inherited from `TestWiring`:
  // `resolutionCache` stays a passthrough. A shared, stateful resolution cache fixes the
  // value for a hint key by whichever row populates it first, so a shuffled re-enrich
  // sweep would resolve differently from an unshuffled one and the order-independence
  // test would fail for a reason that is not an ordering bug. Production really does
  // carry that statefulness, so this is a genuine narrowing of the claim rather than an
  // equivalent substitute — named here rather than left to be discovered.

  /** The archived listing per cinema, read ONCE. Every tick re-serves this same
   *  `Seq[CinemaMovie]`, which is precisely the "identical re-scrape" the
   *  convergence assertion needs — a prod tick that finds nothing changed. */
  lazy val archivedListings: Map[Cinema, Seq[CinemaMovie]] =
    countryRows
      .map(row => row.cinema -> row.films)
      .filter(_._2.nonEmpty)
      .toMap

  private lazy val countryCinemas: Set[Cinema] = CountryScrapeCorpus.cinemasOf(country).toSet
  private def countryRows: Seq[models.ArchivedScrape] = archive.findAll().filter(row => countryCinemas.contains(row.cinema))

  /** The recording's capture of the listings prod's model kept for their facts alone ([[ProdRetained]]): none unless
   *  the replay names its recording's. Overridden where a recording is replayed (the convergence rows, the takes
   *  check), read as a def: `WorkerWiring`'s own initialisation may reach the store below first. */
  def recordedRetained: Seq[services.identity.measures.Listing] = Nil

  /** The recorded kept listings of the venues this replay holds (a sample's draw holds some). */
  private def retainedOfReplay: Seq[services.identity.measures.Listing] = recordedRetained.filter(l => archivedListings.contains(l.cinema))

  // The model's take-up reads the recorded set as prod's reads its store (ListingRetention.retainedAt): the model's
  // input is the listings billed AND those kept, never the billed alone. No history behind a recording's set.
  override lazy val identityRetainedStore: services.tmdb.RetainedListingStore =
    services.tmdb.RetainedListingStore.InMemory(Some(ProdRetained.departures(retainedOfReplay, recordedAt)))


  /** When the replayed recording was made: its newest scrape (none archived: now, as a take-up dates an undated one). */
  private def recordedAt: java.time.Instant = countryRows.flatMap(_.lastSuccess.map(_.at)).maxOption.getOrElse(clock.instant())

  override protected def identityHeldBefore(): Seq[services.identity.measures.Listing] = Nil

  /** The kept listings a resolve of this replay reads beside the listings billed ([[services.identity.ModelRead.corpus]]
   *  of [[archivedListings]]): the recorded set under the take-up's own rule, so a whole resolve (the takes check) and
   *  the model read the same input. */
  def retainedListings(billed: Seq[services.identity.measures.Listing]): Seq[services.identity.measures.Listing] =
    services.identity.ListingRetention.retained(retainedOfReplay, billed, titleNormalizer)

  /** One scraper per archived cinema, replacing the catalogue's HTTP clients.
   *  `PreScrapedCinemaScraper` is production code — the same wrapper
   *  `ScrapeChunkReduceWork` uses to push a reduced chunk set back through the
   *  runner — so the corpus enters the pipeline exactly where a real one does. */
  override lazy val cinemaScrapers: Seq[CinemaScraper] =
    archivedListings.toSeq
      .sortBy(_._1.displayName)
      .map { case (cinema, films) =>
        PreScrapedCinemaScraper.replaying(cinema, films)
      }

  /** The archived cinemas in an order drawn from `rnd`, each serving its films in an order drawn from it — the two
   *  orders production varies (the reaper's due-time queue, a site reordering its list). */
  def shuffledArrivals(rnd: scala.util.Random): Seq[CinemaScraper] =
    rnd.shuffle(archivedListings.toSeq.sortBy(_._1.displayName)).map { case (cinema, films) =>
      PreScrapedCinemaScraper.replaying(cinema, rnd.shuffle(films.toList))
    }
}

object ArchiveReplayWiring {

  /** Every slot free at once: the fleet pace of a wiring that sends nothing. */
  private[tools] object UnpacedFleet extends FleetHostPace {
    def take(host: String, interval: scala.concurrent.duration.FiniteDuration, horizon: scala.concurrent.duration.Duration,
             now: java.time.Instant): Either[java.time.Instant, java.time.Instant] = Right(now)
  }

  /** Points a run at a PARTICULAR tree — a scratch one to prove recording works, a
   *  shared one restored from a CI cache. Only ever an override: unset means the
   *  country's own tree, not a different way of running. */
  val FixturesVar = "KINOWO_CONVERGENCE_ENRICHMENT_FIXTURES"

  /** `true` makes a convergence leg HERMETIC: no live fill, no expiry, and a missing
   *  fixture fails the leg naming it. Set by every dispatched / branch / nightly leg;
   *  left unset only by the RECORDING legs of `Record scrape fixtures`, which are the one
   *  place the tree is allowed to grow. */
  val HermeticVar = "KINOWO_CONVERGENCE_HERMETIC"

  /** Whether the run's configuration asks for a hermetic leg ([[HermeticVar]]). */
  def hermeticIn(harness: settings.HarnessConfiguration): Boolean = harness.hermeticReplay.value

  /**
   * The fixture tree a country's replay reads and records: `enrichment-pl`,
   * `enrichment-de`, `enrichment-uk` under `test/resources/fixtures/` (or under
   * `KINOWO_FIXTURE_ROOT`), which is exactly what CI and `scripts/convergence-local.sh`
   * have always passed explicitly.
   *
   * There is no "no tree" answer, and that is the point. An unconfigured run used to get
   * a wiring that refused HTTP outright: TMDB was handed no key, every cinema DETAIL
   * fetch threw, and the leg ran to completion having enriched nothing — a fixpoint over
   * a corpus with no metadata in it, reported as a pass. A directory that does not exist
   * yet is simply an empty one; the first run fills it and every later run replays it.
   *
   * Resolved from the harness configuration a suite hands in — its own composition root — and passed to
   * the wiring as a value.
   */
  def fixtureDirectory(country: Country, harness: settings.HarnessConfiguration): String =
    harness.enrichmentFixtureTree.fold(s"enrichment-${country.code}")(_.value)

  /**
   * The chain BOTH phases replay through: the recorded tree first, then — behind a recorder that
   * writes back whatever arrives — the remembered verdicts, then `live`.
   *
   * The verdict cache wraps the FULL phase chain `live` (metering, throttle, breaker, rate limit)
   * rather than sitting under it, so a live fill is throttled exactly as production would
   * throttle it while a hit costs nothing. And the live leg is the CACHE when there is one, and
   * the phase chain itself when there isn't: without that second case "no cache" meant "offline
   * behind the fixtures", so every URL the tree didn't already hold failed outright and was
   * never recorded, and a tree that cannot grow re-misses the same URLs for ever.
   *
   * One definition, because the recorder is load-bearing for what a verdict is keyed by: it
   * fetches BYTES to write them, so every verdict it remembers is filed under the BYTES request.
   * A chain built without it (the identity gate's first draft) reads none of them.
   *
   * `keepsExpiredOnFailure` (recording runs only): a response [[EnrichmentFreshness.prune]] expired whose refetch fails
   * comes back from the shelf ([[ExpiredFixtureFallback]]), so a site down for the night keeps its previous answers.
   */
  def recordedChain(fixtureDirectory: String, root: settings.FixtureRoot, cache: Option[EnrichmentCache], live: HttpFetch,
                    fixturesLabel: String, liveLabel: String,
                    replayedFailure: CachingEnrichmentFetch.Replayed => Unit = _ => (),
                    keepsExpiredOnFailure: Boolean = false): HttpFetch = {
    val recorded = new clients.tools.RecordingHttpFetch(
      fixtureDirectory, cache.fold(live)(new CachingEnrichmentFetch(_, live, replayedFailure)), foldYear = false, root = root)
    val tree     = java.nio.file.Paths.get(root.of(fixtureDirectory))
    new FallbackHttpFetch(Seq(
      fixturesLabel -> new clients.tools.FakeHttpFetch(fixtureDirectory, strict = true, foldYear = false, root = root),
      liveLabel     -> (if keepsExpiredOnFailure then new ExpiredFixtureFallback(recorded, EnrichmentFreshness.shelfOf(tree), tree)
                        else recorded)), Stopwatch.System)
  }
}
