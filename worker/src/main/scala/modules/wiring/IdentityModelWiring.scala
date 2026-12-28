package modules.wiring

import tools.ReplyTap

/** ── The incremental identity model ─────────────────────────────────────────
 * The resolver kept current by events (docs/design/identity-resolver.md §20) instead of a
 * whole-corpus resolve per tick: each venue's accepted listing as the intake publishes it, each TMDB
 * answer the store files and each venue page the enrichment reads, drained on one thread; its
 * families persist in `identity_model_families`, so a restart takes them up and re-resolves only what
 * moved while it was down. The projection (`IdentityProjectionWiring`) writes its films.
 */
trait IdentityModelWiring { self: WorkerWiring =>

  lazy val identityReads: services.identity.vocabulary.ObservationReads = new services.identity.vocabulary.ObservationReads

  // The identity model's TMDB and IMDb answers, normalized as they are fetched (`TmdbStore`): a film,
  // a person and a question each once, as native BSON holding only what the resolver reads. Filled
  // by the pipeline's client (`identityLookupFetch`) and the fill; read by the model. Where the model
  // runs, in the country's database — documents, store and family answers as one layer.
  protected lazy val identityTmdbLayer: services.tmdb.IdentityTmdbLayer =
    new services.tmdb.IdentityTmdbLayer(mongoConnection.database, clock, identityHistory, configuration.commit.value,
      new services.tmdb.InMemoryTmdbDocuments, threadPools = threadPools)
  /** The identity system's history (`identity_history`, a month of it): every answer, venue page and listing the model
   *  read as it moved, every read that failed, and every take the projection moved with what decided it — what
   *  `scripts/identity-replay` resolves a past moment from and `scripts/identity-why` explains a take change by. */
  // Written on a thread of its own (AsyncIdentityHistory): no caller waits on it, a document's queued changes coalesce
  // into its latest, a full queue drops and counts -- except the take entries, written with the projection (a killed
  // worker loses no take).
  lazy val identityHistory: services.tmdb.IdentityHistory =
    services.tmdb.IdentityHistory.composed(
      mongoConnection.database.fold[services.tmdb.IdentityHistory](services.tmdb.IdentityHistory.Discard)(db =>
        managedResources.stopping(new services.tmdb.AsyncIdentityHistory(threadPools,
          new services.tmdb.MongoIdentityHistory(db, workerMetrics.ttlIndexMismatches),
          workerMetrics.identityModel.historyDropped(country.code)))),
      identityHistoryOverrides)
  /** The model's input gate (docs/design/identity-structural-fixes.md, fix 1): a listing's version is taken in once its
   *  never-attempted venue page (`pages`) and the questions its own facts put to the families were each attempted, asked
   *  ahead of the agreement's queue, and at most `ModelInputGate.MaxHold` -- while [[WorkerWiring.modelReadiness]] gates. */
  def identityModelReadiness(pages: services.identity.PageWait): services.identity.ListingReadiness =
    WorkerWiring.modelReadiness(services.identity.ListingReadiness.ofPage(pages), identityListingReadiness)
  /** The listings the model's input gate holds, persisted (`identity_pending`): what a take-up resumes. */
  lazy val identityPendingStore: services.tmdb.PendingListingStore =
    mongoConnection.database.fold[services.tmdb.PendingListingStore](new services.tmdb.PendingListingStore.InMemory())(
      new services.tmdb.MongoPendingListingStore(_))
  /** Every listing that left, with its facts and departure, persisted (`identity_retained`): the input ListingRetention keeps from. */
  lazy val identityRetainedStore: services.tmdb.RetainedListingStore =
    mongoConnection.database.fold[services.tmdb.RetainedListingStore](services.tmdb.RetainedListingStore.InMemory())(
      services.tmdb.MongoRetainedListingStore.indexed(_))
  /** The listings the identity history last saw the model hold: what the kept set starts from before it was ever
   *  persisted (`RetainedListingStore.fromHistory`). */
  protected def identityHeldBefore(): Seq[services.identity.measures.Listing] =
    mongoConnection.database.fold(Seq.empty[services.identity.measures.Listing]) { db =>
      val reader = new services.tmdb.MongoIdentityHistory(db, workerMetrics.ttlIndexMismatches)
      services.tmdb.RetainedListingStore.fromHistory(
        reader.since(Seq(services.tmdb.HistoryEntry.Listing), clock.millis() - services.tmdb.IdentityHistory.Kept.toMillis))
    }
  /** The take history's last film change of each listing within the reversal count's horizon, as the count holds them
   *  (`TakeHistory.reversalsHeld`), with the instant it was read at -- the clock read once for both: none without a
   *  database, or when the read fails (logged). */
  protected def identityReversalsHeld(): services.identity.TakeReversals.Seed = {
    val now = clock.millis()
    val held = mongoConnection.database.fold(Seq.empty[(models.ListingKey, services.identity.TakeReversals.Held)]) { db =>
      val reader = new services.tmdb.MongoIdentityHistory(db, workerMetrics.ttlIndexMismatches)
      scala.util.Try(services.tmdb.TakeHistory.reversalsHeld(reader, now))
        .recover { case scala.util.control.NonFatal(e) => logger.warn(s"take reversals: the take history not read, counting from none: $e"); Nil }.getOrElse(Nil)
    }
    services.identity.TakeReversals.Seed(held, now)
  }
  /** How this wiring's history differs from the worker's (`IdentityHistory.Override`): none in production; a harness's
   *  wiring names its own. */
  protected def identityHistoryOverrides: Set[services.tmdb.IdentityHistory.Override] = Set.empty
  lazy val identityTmdbDocuments: services.tmdb.TmdbDocuments = identityTmdbLayer.documents
  /** The layer's document cache, by cache name, for `registerCacheMetrics`. */
  lazy val identityTmdbCacheOccupancies: Seq[(String, () => tools.CacheOccupancy)] = identityTmdbLayer.cacheOccupancies
  /** The store's retention (`TmdbStoreSweep`): answers the model no longer reads, and stale gap markers. */
  lazy val identityTmdbSweep: services.tmdb.TmdbStoreSweep =
    new services.tmdb.TmdbStoreSweep(identityTmdbLayer.backend,
      liveKeys = now => identityModel.peek(WorkerWiring.IdentityModelPeek, now).map(_ => identityReads.trackedKeys), clock)
  lazy val identityTmdbSweepSchedule: services.tasks.ClaimedPeriodicTask = managedResources.stopping(
    new services.tasks.ClaimedPeriodicTask("tmdb-store-sweep", () => { val _ = identityTmdbSweep.sweep(); tools.TickRun.Completed },
      services.tmdb.TmdbStoreSweep.Interval, WorkerWiring.TmdbSweepInitialDelay, scheduledRunStore, clock, ticks, threadPools = threadPools))
  lazy val identityTmdbStore: services.tmdb.TmdbStore = identityTmdbLayer.store
  lazy val identityTmdbNormalizer: services.lookupfill.TmdbNormalizer =
    new services.lookupfill.TmdbNormalizer(identityTmdbStore, tmdbJsonBodies,
      new services.tmdb.KeptFailures(identityHistory, clock, configuration.commit.value))
  /** Keeps the store current from TMDB's change lists (`TmdbChangesSweep`): each day's edits checked at a
   *  pace spread over the day, from the country's own hashed phase, through the lookup chain (`enrichmentFetch`). */
  lazy val identityTmdbChanges: services.lookupfill.TmdbChangesSweep =
    new services.lookupfill.TmdbChangesSweep(identityTmdbStore, identityTmdbDocuments,
      new ReplyTap(enrichmentFetch, identityTmdbNormalizer), tmdbClientOver,
      country.language.toLanguageTag, services.lookupfill.TmdbChangesSweep.Schedule.forCountry(country.code), clock)
  /** The sweep's minute ticks, each spending a minute's allowance. */
  lazy val identityTmdbChangesSchedule: services.tasks.ClaimedPeriodicTask = managedResources.stopping(
    new services.tasks.ClaimedPeriodicTask("tmdb-changes-sweep", () => identityTmdbChanges.tick().run,
      services.lookupfill.TmdbChangesSweep.TickInterval,
      configuration.identityLookupFillInitialDelay(WorkerWiring.DefaultIdentityLookupFillInitialDelay).value, scheduledRunStore, clock, ticks, threadPools = threadPools))
  /** An operator's TMDB films just edited, fetched again with the questions of the families they reach
   *  (`TmdbFilmRefresh`, the `tmdb-films` source of a `RefreshSource` task), through the lookup chain (`enrichmentFetch`). */
  lazy val identityTmdbFilmRefresh: services.lookupfill.TmdbFilmRefresh =
    new services.lookupfill.TmdbFilmRefresh(
      new ReplyTap(enrichmentFetch, identityTmdbNormalizer),
      services.lookupfill.TmdbFilmRefresh.liveLookups(tmdbClientOver),
      families = () => identityModel.caughtUp(WorkerWiring.IdentityModelPeek)(engine =>
        services.lookupfill.TmdbFilmRefresh.Family.of(engine.familyQuestions, engine.listings)), fold = titleNormalizer.sanitize)
  /** The model's answers due to be asked again for their age (`QuestionRenewals`): its questions, then the records and
   *  people it reads, while it is taken up. */
  lazy val identityRenewals: services.tmdb.QuestionRenewals =
    new services.tmdb.QuestionRenewals(identityTmdbStore, identityTmdbLayer.backend, country.language.toLanguageTag,
      questions = now => identityModel.peek(WorkerWiring.IdentityModelPeek, now).fold(Seq.empty[(Set[services.identity.vocabulary.CandidateQuery], Boolean)])(_.questions),
      liveKeys = now => identityModel.peek(WorkerWiring.IdentityModelPeek, now).map(_ => identityReads.trackedKeys))
  // The model is the country's identity: the intake's accepted listings, answered from the model's
  // store and asked live on a gap (`cutoverLookups`).
  lazy val identityModel: services.identitymodel.IdentityModelService = {
    import services.identity.*
    import services.identity.measures.Listing
    import services.identitymodel.IdentityModelService
    val pinStore = new MongoPinStore(mongoConnection.database)
    // The current model's lookups, written at each rebuild and read by the model's log and metrics: a published value.
    val tracked  = new java.util.concurrent.atomic.AtomicReference(Option.empty[TrackedLookups])
    // A new listing's unread venue page is asked for, read into venue_pages by a ReadVenuePage task; the model's input
    // gate takes the listing in once it is read or its read was attempted.
    val pageWait = new services.identityvenuepages.VenuePageWait(identityPageReaders, venuePageIndex, taskQueue, freshnessStore, clock)
    val model = new IdentityModelService(
      newModel   = () => {
        // the one builder of a resolve's inputs, the drift checks' and the identity slice's too
        val inputs = ResolveInputs.of(pinStore.all())
        val lookupsNow = new TrackedLookups(cutoverLookups(identityReads, Some(identityPrefetchPool)), identityReads, new BatchReads)
        tracked.set(Some(lookupsNow))
        inputs.incremental(lookupsNow, titleNormalizer,
          store = mongoConnection.database.fold[IdentityModelStore](new InMemoryIdentityModelStore)(new MongoIdentityModelStore(_)),
          code = IdentityRules.codeVersion, traces = identityTraces, takeUpThreads = WorkerWiring.IdentityTakeUpThreads)
      },
      reads      = identityReads,
      archive    = () => Listing.distinct(Listing.all(identityListingIntake.identities(liveCinemas), titleNormalizer)),
      normalizer = titleNormalizer,
      settle     = WorkerWiring.IdentityModelSettle,
      scheduler  = identityModelScheduler,
      metrics    = workerMetrics.identityModel.forCountry(country.code),
      batched    = onModelBatch,
      reading    = () => tracked.get.fold("")(_.render),
      batchReads = () => tracked.get.fold(BatchReads.Counts.None)(_.lastBatchReads),
      beforeDrain = () => venuePageIndex.settle(),
      pageWait   = pageWait,
      takenUp    = () => identityModelTakenUp(),
      clock      = clock,
      history    = identityHistory,
      build      = configuration.commit.value,
      retained   = services.identitymodel.ListingRetainer.Settings(identityRetainedStore, () => identityHeldBefore(),
        configuration.identityRetentionWindow(WorkerWiring.DefaultRetentionWindow).duration),
      gate       = services.identitymodel.ModelInputGate.Settings(identityModelReadiness(pageWait), identityPendingStore))
    identityTmdbStore.onChanged(model.observed)
    model
  }
  /** The model's TMDB and IMDb answers from its normalized store, and venue details from venue_pages
   *  ([[venuePageIndex]]) — what the model reads first ([[cutoverLookups]]). */
  def storedLookups(reads: services.identity.vocabulary.ObservationReads = services.identity.vocabulary.ObservationReads.Untracked): services.identity.IdentityLookups =
    new services.lookupfill.StoredTmdbLookups(identityTmdbStore, country.language.toLanguageTag, venueDetailLookups(reads), reads,
      workerMetrics.identityModel.storeUnread(country.code))
  /** What the venues' own detail pages state of their listings ([[venuePageIndex]]). */
  def venueDetailLookups(reads: services.identity.vocabulary.ObservationReads = services.identity.vocabulary.ObservationReads.Untracked): services.identity.IdentityLookups =
    new services.identity.VenuePageLookups(services.identityvenuepages.VenuePageDetails.of(identityPageReaders, venuePageIndex, reads))

  /** What a drain of the identity model sets off: the projection of what moved and the fill of the gaps it found.
   *  Neither runs on a period. */
  protected[modules] def onModelBatch(batch: services.identitymodel.ModelBatch): Unit = if batch.moved then {
    identityProjection.asked(services.identityprojection.IdentityProjection.Trigger.Scrape)
    identityProjectionTrigger.request(); identityFillTrigger.request()
  }

  /** A cut-over model's lookups, the batch adapter ([[services.lookupfill.StoredFirstLookups]]): [[storedLookups]] first,
   *  and a TMDB or IMDb question the store has no answer to asked live through `identityLookupFetch` -- side by side on
   *  `pool`, each ask over its own requests -- which files the answer into the store. */
  def cutoverLookups(reads: services.identity.vocabulary.ObservationReads = services.identity.vocabulary.ObservationReads.Untracked,
                     pool: Option[java.util.concurrent.ExecutorService] = None): services.identity.IdentityLookups =
    new services.lookupfill.StoredFirstLookups(storedLookups(reads),
      services.lookupfill.LiveAsks.perAsk(identityLookupFetch, tmdbClientOver), clock, identityLiveAsks, pool)
  /** Which of the model's gaps are asked live, and when one is given up on: the question memory's. */
  protected def identityLiveAsks: services.lookupfill.LiveAsks = services.lookupfill.LiveAsks.remembered(identityQuestionMemory)

  /** What was asked and left unanswered, and when it is due again: one memory for the fill, the model's live asks and
   *  the agreement's questions ([[services.tmdb.QuestionMemory]]). */
  lazy val identityQuestionMemory: services.tmdb.QuestionMemory =
    new services.tmdb.QuestionMemory(identityTmdbDocuments, country.language.toLanguageTag,
      workerMetrics.identityModel.settledUnavailable(country.code))

  /** `venue_pages`: every venue detail page read, written once by page (`VenuePageReader`). */
  lazy val venuePageStore: services.venuepages.VenuePageStore =
    new services.tmdb.HistoryVenuePageStore(newVenuePageStore, identityHistory, clock, configuration.commit.value)
  /** The store [[venuePageStore]] holds, built once. */
  protected def newVenuePageStore: services.venuepages.VenuePageStore =
    mongoConnection.database.fold[services.venuepages.VenuePageStore](new services.venuepages.InMemoryVenuePageStore)(
      new services.venuepages.MongoVenuePageStore(_))

  /** The venue detail pages read into venue_pages, as the identity model reads them. */
  lazy val venuePageIndex: services.identityvenuepages.VenuePageIndex = {
    import services.identityvenuepages.VenuePageIndex
    identityTmdbLayer.feed.subscribe(key => if VenuePageIndex.isKey(key) then identityModel.observed(key))
    new VenuePageIndex(venuePageStore, changed = identityTmdbLayer.feed.publish)
  }

  /** Where the model files which rules decided each listing (`identity_traces`, read by the admin
   *  page only): beside its families in the country's database, or nowhere without one. ONE for every model a
   *  rebuild makes: a store apiece left each replaced model's writer thread idle for the life of the process,
   *  and its queued writes racing the new model's. */
  protected lazy val identityTraces: services.identity.IdentityTraceStore =
    managedResources.register("identity traces", newIdentityTraces)(_.close())
  /** The store [[identityTraces]] holds, built once. */
  protected def newIdentityTraces: services.identity.IdentityTraceStore =
    identityTracesDatabase.fold[services.identity.IdentityTraceStore](services.identity.IdentityTraceStore.Discard)(
      new services.identity.MongoIdentityTraceStore(_, threadPools))
  /** The database [[identityTraces]] writes into: the wiring's own. */
  protected def identityTracesDatabase: Option[org.mongodb.scala.MongoDatabase] = mongoConnection.database

  /** The threads the model's lookups prefetch on: each question waits on store round-trips, so a
   *  take-up is bound by how many are in flight, not by CPU. Virtual, and many: the store coalesces
   *  the reads and writes they file answers with into one round-trip per batch
   *  (`CoalescedTmdbDocuments`), so they share connections of the pool instead of each holding one. */
  protected lazy val identityPrefetchPool: java.util.concurrent.ExecutorService =
    managedResources.executor("identity prefetch")(tools.DaemonExecutors.boundedVirtualPool(s"identity-prefetch-${country.code}",
      WorkerWiring.IdentityPrefetchThreads, WorkerWiring.IdentityPrefetchQueue, tools.WhenFull.RunOnCaller))

  /** One daemon thread for the model: it is not thread-safe, and every event is drained on it. */
  protected lazy val identityModelScheduler: java.util.concurrent.ScheduledExecutorService =
    managedResources.executor("identity model")(tools.DaemonExecutors.scheduler(s"identity-model-${country.code}"))

  // The model's PACED LIVE LOOKUP FILL (docs/design/identity-resolver.md §19), on its own claimed
  // schedule (`identityLookupRefreshSchedule`): the model asks live only what its store lacks, so an
  // answer the store holds is renewed here — a search that found nothing before TMDB had the film
  // (`QuestionRenewals`) — and any question still open; a record TMDB changed since is `identityTmdbChanges`'.
  // Through the lookup chain (`enrichmentFetch`: its 429 gate, breaker and pace), at most
  // `KINOWO_IDENTITY_SHADOW_LOOKUP_RATE` per minute, the answers filed in the model's TMDB store.
  lazy val lookupFill: services.lookupfill.LookupFill =
    new services.lookupfill.LookupFill(
      wanted      = services.lookupfill.LookupFill.Wanted(
        questions = now => identityModel.peek(WorkerWiring.IdentityModelPeek, now.toEpochMilli).fold(services.identity.vocabulary.AnswersChanged.Empty)(_.gaps),
        renewals  = identityRenewals.due,
        ledger    = new services.lookupfill.LookupFillLedger(identityQuestionMemory, identityTmdbNormalizer.recordAbsent)),
      chain       = new services.lookupfill.LookupFillChain(tmdbClientOver, enrichmentFetch, identityTmdbNormalizer, lookupFillTurns),
      pacing      = services.lookupfill.LookupFill.Pacing(
        rate      = () => configuration.identityLookupFillRate(WorkerWiring.DefaultLookupFillRate),
        window    = () => identityLookupFillInterval),
      reporting   = services.lookupfill.LookupFill.Reporting(workerMetrics.identityLookupFill.lookupsForCountry(country.code), ticks),
      executor    = lookupFillExecutor,
      clock       = clock)

  /** Fills the model's gaps as a drain finds them, not only on the period below (which stays for what ages: refreshes
   *  due, gaps remembered as unanswered). A round asks what the rate allows since the last. */
  lazy val identityFillTrigger: services.identity.vocabulary.EventTrigger =
    new services.identity.vocabulary.EventTrigger(() => { lookupFill.start(); true }, services.movies.MovieChangeStream.Debounce.Worker,
      identityProjectionTriggerScheduler, clock)

  def identityLookupFillInterval: settings.IdentityLookupFillInterval =
    configuration.identityLookupFillInterval(WorkerWiring.DefaultLookupFillInterval)
  /** The fill's rounds, every `KINOWO_IDENTITY_SHADOW_INTERVAL_SECONDS` (30 minutes). */
  lazy val identityLookupRefreshSchedule: services.tasks.ClaimedPeriodicTask = managedResources.stopping(
    services.lookupfill.LookupFillSchedule(lookupFill, identityLookupFillInterval.value,
      configuration.identityLookupFillInitialDelay(WorkerWiring.DefaultIdentityLookupFillInitialDelay).value, scheduledRunStore, clock, ticks,
      threadPools))

  /** The turns a fill round's asks take at its pace, each handed out by a tick of the fill's own scheduler; a replay
   *  harness's asks reach no host, and take turns that never wait. */
  protected def lookupFillTurns: scala.concurrent.duration.FiniteDuration => tools.Turns =
    tools.Turns.scheduled(lookupFillPace)

  /** The fill's pace: one daemon thread ticking each round's turns, shut by the root's stop. */
  protected lazy val lookupFillPace: java.util.concurrent.ScheduledExecutorService =
    threadPools.scheduler(s"identity-lookup-pace-${country.code}")

  /** One daemon thread for the fill's rounds, which wait their turn between asks. */
  protected lazy val lookupFillExecutor: java.util.concurrent.ExecutorService =
    managedResources.executor("identity shadow lookups")(tools.DaemonExecutors.boundedEC(s"identity-shadow-lookups-${country.code}", 1))
}
