package modules.wiring


import scala.concurrent.duration.*

import services.MongoConnection
import services.readmodel.ShareCardLedger
import services.sharecards.*
import services.tasks.{ClaimedEnqueueReaper, TaskWork}
import models.Enqueued
import models.TaskType
import settings.MongoTuning
import settings.{ShareCardBackfillMaxBacklog, ShareCardMinimumFree, ShareCardStorageBudget}

/** ── Film and city share cards ──────────────────────────────────────────────
 *  The worker renders each film's and each city's Open Graph card into this country's share-card directory
 *  (`KINOWO_SHARE_CARD_DIR`, default `/share-cards` — the pod's mount of the node's
 *  `/var/lib/kinowo/share-cards/<cc>`; a process running several countries sets it to
 *  `/share-cards/{cc}`), and the projection records each card's path and version on `web_movies`.
 *  Everything runs on the task queue — renders, the prune and budget passes, the end of a
 *  first-publish hold, with the backfill riding their completions and the projection's — except
 *  the Facebook re-scrapes, which the whole fleet queues in its shared database and drains on one
 *  quota, each country on its own thread ([[FacebookRescrapeDrain]]). Without a writable directory the whole
 *  pipeline is off and the projection runs with [[ShareCardLedger.none]]. */
trait ShareCardWiring { self: WorkerWiring =>
  private val BudgetPruneInterval = 10.minutes
  private val BudgetPruneInitialDelay = 4.minutes
  private val DailyPruneInterval = 24.hours
  private val DailyPruneInitialDelay = 5.minutes
  private val CityCardInterval = 1.minute
  private val CityCardInitialDelay = 3.minutes

  lazy val shareCardStore: ShareCardStore = {
    val directory = configuration.shareCardDirectory.forCountry(country)
    new ShareCardStore(directory, ShareCardRoom.onVolumeOf(directory,
      configuration.shareCardMinimumFree(ShareCardMinimumFree(ShareCardWiring.DefaultMinimumFreeMb * 1024 * 1024)), shareCardMetrics.refused))
  }

  lazy val shareCardsEnabled: Boolean = shareCardStore.usable

  lazy val shareCardMetrics: ShareCardMetrics = workerMetrics.shareCardSeries.forCountry(country.code)

  lazy val shareCardBudget: ShareCardStorageBudget = configuration.shareCardStorageBudget(ShareCardStorageBudget(ShareCardWiring.DefaultBudgetMb * 1024 * 1024))

  /** Posters download directly, except those of a site that blocks the worker's IP, which go through the
   *  egress its scrapes use: Multikino 403s the worker's IP on every poster as on its pages (the proxy), biletyna.pl
   *  refuses it (the proxy), Odeon's Vista CDN refuses it (the proxy), Kino Kryterium's portal times it out (Zyte). Those routes are PAID, so a poster that fails on
   *  one is remembered rather than asked for again by every render and every daily backfill. */
  private lazy val posterDownload: PosterDownload = PosterDownload.routed(new HttpPosterDownload(tls = tlsContext), posterEgressRoutes)

  /** The poster hosts that block the worker's IP, each by the egress its scrapes use — for every poster download: every
   *  host the scraper catalog reads through an egress ([[services.cinemas.CinemaScraperCatalog.egressByHost]]), and
   *  Multikino's and Odeon's each on a poster route of its own (its own breaker, off the scrapes' /uptime row). */
  lazy val posterEgressRoutes: Map[String, PosterDownload] =
    cinemaScraperCatalog.egressByHost.map { case (host, egress) => host -> remembered(egress) } +
      (java.net.URI.create(services.cinemas.pl.MultikinoClient.HomeUrl).getHost -> remembered(multikinoPosterFetch)) ++
      services.cinemas.common.CinemaScraper.hostsOf(services.cinemas.uk.VistaChain.Odeon.apiBase).map(_ -> remembered(odeonPosterFetch))

  /** A PAID poster route, a failure on it remembered rather than asked again by every render and backfill. */
  private def remembered(egress: tools.HttpFetch): PosterDownload =
    new RememberedFailurePosterDownload(new EgressPosterDownload(egress), shareCardStore.failedPosters, clock)

  /** Shrinks each poster to the card's slot — through the process's one gate, shared with every
   *  other country's renders. */
  lazy val posterShrinker: VipsPosterShrinker =
    new VipsPosterShrinker(
      binary      = VipsPosterShrinker.locate(configuration.executableSearchPath),
      memoryCap   = configuration.posterDecodeMemoryCap(VipsPosterShrinker.DefaultMemoryCap),
      gate        = posterShrinkGate)

  lazy val shareCardService: ShareCardService = new ShareCardService(
    country, shareCardStore,
    new ShareCardDrawing(shareCardStore,
      new ShareCardPosters(shareCardStore, posterDownload, posterShrinker, shareCardMetrics, stopwatch), shareCardMetrics, clock),
    ShareCardService.Outbox(taskQueue, shareCardRescrapes), shareCardMetrics, clock)

  /** The fleet database — one for every country's worker, on the same cluster (and, in a
   *  multi-country process, the same client) as the country's own. Never refuses the boot: refused, it is the
   *  Facebook re-scrapes, the fleet's host pace and its OMDb budget that go without it. Wanted where the country's
   *  own is required: one probe failing at boot no longer leaves them without it for the process's life — it
   *  reconnects in the background, and the worker restarts to rebind them ([[databaseBindings]]). */
  lazy val fleetMongoConnection: MongoConnection =
    new MongoConnection(settings.MongoConnectionSettings.of(mongoAddress.uri, fleetDatabaseName,
      MongoTuning.from(configuration, settings.ProcessTier.Worker)), ShareCardWiring.fleetRequirement(mongoRequirement), sharedMongoClient)

  /** `MONGODB_FLEET_DB`, else `kinowo_fleet` ([[services.FleetDatabase]]). */
  lazy val fleetDatabaseName: settings.MongoDatabaseName = services.FleetDatabase.name(configuration.fleetDatabase)

  private lazy val facebookGraph: Option[services.facebook.FacebookGraph] = services.facebook.FacebookGraph.fromConfiguration(configuration, tlsContext)

  /** The fleet's re-scrape queue, when there is anything to send with and anywhere to queue. */
  private lazy val facebookRescrapeStore: Option[FacebookRescrapeStore] =
    facebookGraph.flatMap(_ => fleetMongoConnection.database).map(db =>
      new MongoFacebookRescrapeStore(db.getCollection(services.facebook.MongoFacebookSlots.Collection)))

  /** The film pages Facebook has fetched, as the web records them: the only pages worth a
   *  re-scrape. Present whenever the queue is — the same database. */
  private lazy val facebookFetches: Option[services.facebook.MongoFacebookFetches] =
    facebookRescrapeStore.flatMap(_ => fleetMongoConnection.database).map { db =>
      val fetches = new services.facebook.MongoFacebookFetches(db.getCollection(services.facebook.FacebookFetches.Collection))
      fetches.ensureExpiry(workerMetrics.ttlIndexMismatches)
      fetches
    }

  lazy val shareCardRescrapes: ShareCardRescrapes = facebookRescrapeStore match {
    case Some(store) => new FacebookRescrapeQueue(store, country.code)
    case None =>
      if facebookGraph.isDefined then logger.warn(s"share card: Facebook re-scrapes are OFF for ${country.code} — " +
        s"the fleet database ${fleetDatabaseName.value} could not be reached or used")
      ShareCardRescrapes.disabled(shareCardMetrics)
  }

  /** This country's side of draining the fleet's re-scrape queue, on its own thread. */
  lazy val facebookRescrapeDrain: Option[FacebookRescrapeDrain] = managedResources.stoppingEach(
    for  store <- facebookRescrapeStore; graph <- facebookGraph if shareCardsEnabled; fetches <- facebookFetches 
    yield new FacebookRescrapeDrain(
      new RescrapeFilmExpansion(store, new FilmPageUrls(readModelRepository, country, clock), fetches, country.code),
      new RescrapePageSender(store, graph,
        new RescrapeReplies(store, new services.facebook.FacebookUsageBrake(store, clock), shareCardMetrics), country.code, shareCardMetrics),
      country.code, stopwatch, clock, ticks, threadPools = threadPools))

  def startFacebookRescrapes(): Unit = facebookRescrapeDrain.foreach(_.start())

  /** Closes the fleet database — only when this wiring opened it; the drain itself is a managed resource. */
  def closeFleetConnection(): Unit = facebookRescrapeStore.foreach(_ => fleetMongoConnection.close())

  /** What the projection asks about share cards — and tells the backfill which films are on screen. */
  lazy val shareCardLedger: ShareCardLedger =
    if shareCardsEnabled then new BackfilledShareCardLedger(shareCardService, shareCardBackfill) else ShareCardLedger.none

  lazy val shareCardJanitor: ShareCardJanitor = new ShareCardJanitor(
    shareCardStore, new services.sharecards.LiveShareCards(readModelRepository), shareCardBudget, shareCardMetrics, clock,
    refresh = readModelProjector.refreshShareCard, cities = CardPlace.all(country).iterator.map(_.slug).toSet)

  /** The country's city cards, each re-rendered weekly at its own phase, and its home card, every two weeks. */
  lazy val cityCardService: CityCardService =
    new CityCardService(CardPlace.all(country), shareCardStore, new CityCardWriter(shareCardStore,
      new CityFilms(readModelRepository, country.cities.iterator.map(_.slug).toSet),
      tools.CityCardRenderer.Brand(country.brandName, country.shareHost, country.filmwebEnabled), shareCardMetrics),
      taskQueue, shareCardMetrics, clock, schedule = CityCardService.schedule)

  lazy val shareCardBackfill: ShareCardBackfill =
    new ShareCardBackfill(shareCardService, readModelRepository, taskQueue, shareCardMetrics, clock,
      writer = threadPools.singleThreadExecutor("share-card-backfill", ShareCardBackfill.WriterQueue),
      maxBacklog = configuration.shareCardBackfillMaxBacklog(ShareCardBackfillMaxBacklog(ShareCardBackfill.DefaultMaxBacklog)))

  lazy val shareCardFollowUp: ShareCardFollowUp =
    new ShareCardFollowUp(shareCardStore, shareCardService.superseded, readModelProjector.refreshShareCard, readModelProjector.releaseShareCardHold)

  lazy val shareCardHandlers: Seq[TaskWork] =
    if !shareCardsEnabled then Nil
    else Seq(
      new RenderShareCardWork(shareCardService),
      new PruneShareCardsWork(shareCardJanitor),
      new ReleaseShareCardHoldWork(() => readModelProjector.releaseExpiredHolds()),
      new RenderCityCardWork(cityCardService))

  /** The recurring enqueues: the budget pass every ten minutes (first four after boot), the full
   *  prune daily at 03:00 UTC (or five minutes after a boot that finds that day's prune never ran). Each window is claimed, so one replica enqueues it. */
  lazy val shareCardReapers: Seq[ClaimedEnqueueReaper] = managedResources.stoppingEach(
    if !shareCardsEnabled then Nil
    else {
      def enqueue(taskType: TaskType, key: String, payload: Map[String, String]): () => Enqueued =
        () => taskQueue.enqueued(taskType, key, payload, submittedAt = clock.instant())
      Seq(
        new ClaimedEnqueueReaper("share-card-budget",
          enqueue(TaskType.PruneShareCards, "share-card-budget", Map(PruneShareCardsWork.ModeKey -> PruneShareCardsWork.Budget)),
          BudgetPruneInterval, BudgetPruneInitialDelay, scheduledRunStore, clock, ticks = ticks, threadPools = threadPools),
        new ClaimedEnqueueReaper("share-card-prune",
          enqueue(TaskType.PruneShareCards, "share-card-prune", Map(PruneShareCardsWork.ModeKey -> PruneShareCardsWork.Daily)),
          DailyPruneInterval, DailyPruneInitialDelay, scheduledRunStore, clock, ClaimedEnqueueReaper.Timing.Aligned(ShareCardWiring.DailyPruneAt), ticks, threadPools = threadPools),
        // The city cards' weekly spread, ticked every minute like the scrape reaper.
        new ClaimedEnqueueReaper("city-card", () => cityCardService.enqueueDue(), CityCardInterval, CityCardInitialDelay, scheduledRunStore, clock, ticks = ticks, threadPools = threadPools))
    })
}

object ShareCardWiring {
  /** The fleet database's requirement for a worker whose own database is `countrys`: wanted (reconnected) where
   *  the country's is required, optional where the country's is (a test, a local opt-out). */
  def fleetRequirement(countrys: services.MongoRequirement): services.MongoRequirement =
    if countrys == services.MongoRequirement.Required then services.MongoRequirement.Wanted else services.MongoRequirement.Optional

  /** When the daily share-card prune runs, past midnight UTC: a fixed time, so its burst of
   *  deletions lands at one place on the dashboard however the day's deploys fall. */
  val DailyPruneAt: FiniteDuration = 3.hours

  /** Each country's share-card budget, in MB (`KINOWO_SHARE_CARD_BUDGET_MB`): 6 GiB, raised from 3 when
   *  Germany's new venues took its current cards past 2.2 GB in a night (ShareCardBudgetSpec). Five
   *  countries at it (30 GiB, plus the floor below) are under a quarter of k3s-worker-1's root; the
   *  free-space floor, not this, guards the node. A `KINOWO_SHARE_CARD_BUDGET_MB` in the gitops
   *  worker base overrides this default for every country. */
  val DefaultBudgetMb: Long = 6144

  /** The free space the cards leave on their volume, in MB (`KINOWO_SHARE_CARD_MIN_FREE_MB`): 4 GiB,
   *  under FilesystemSpaceCritical's 7% of k3s-worker-1's 160 GB root, so the node's own alerts fire
   *  first and this floor only ever stops the cards being what fills it. */
  val DefaultMinimumFreeMb: Long = 4096
}
