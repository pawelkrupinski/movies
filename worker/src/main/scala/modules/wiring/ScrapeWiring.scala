package modules.wiring

import java.util.concurrent.ExecutorService

import scala.concurrent.duration.DurationLong

import models.{Cinema, CitySlug, WebediaTheaterId}
import services.MongoCachingDetailFetch
import services.alerts.{FallbackAlert, GoneVenueAlertingArchive}
import services.cinemas.common.{AdaptiveTimeoutScraper, CinemaClientMarkers, CinemaScrapeRunner, CinemaScraper, FallbackAfter, FallbackEligibility, FirstAnsweringScraper, FlicksClient, ListingFeed, RetryingCinemaScraper, SourceFallbackScraper, SourceUrlResolution, UptimeRecordingScraper}
import services.cinemas.de.GermanFeed
import services.cinemas.pl.{FilmwebCinemaId, FilmwebCinemaIdResolver, FilmwebShowtimesClient}
import services.cinemas.{ChainFlicksFallback, CinemaScraperCatalog}
import services.fallback.{FallbackEvent, FallbackState, FallbackStore, MongoFallbackStore}
import services.schedule.AlwaysClaimScheduledRunStore
import services.scrapes.{MongoScrapeArchiveRepository, ScrapeArchiveRepository}
import services.tasks.{ClaimedPeriodicTask, InMemoryScrapeCostStore, MongoScrapeCostStore, ProxyParking, ScrapeCadence, ScrapeCinemaHandler, ScrapeCostEstimates, ScrapeCostStore, ScrapeFreshnessPolicy, ScrapePhasePlanner, ScrapeReaper, DueScrapes, ScrapeAdmission, ScrapeEnqueuer, ScrapeTick, GonePageScrapePolicy, PlainCinemaScrape}
import settings.{ScrapeBootRamp, ScrapeEnqueueSpreadSlices, ScrapeInitialDelay, ScrapeMaxEnqueuePerTick, ScrapeMaxOutstandingTasks, ScrapeTasksPerVenue}
import tools.{DaemonExecutors, HostScrapeStats}

/** The per-city scraper graph, the wraps every production scrape runs under
 *  (retry, adaptive timeout, uptime recording, Filmweb/Flicks fallback), and the
 *  plain-scrape task path: handler + the reaper that enqueues it. The chunked
 *  (map-reduce) path is [[ChunkScrapeWiring]]. */
trait ScrapeWiring { self: WorkerWiring =>

  // ── Cinema scrapers ───────────────────────────────────────────────────────
  // The per-city scraper graph lives in CinemaScraperCatalog (Mongo-free, so a
  // diagnostic like diagnostics.FilmwebDiff can build the real scrapers without the
  // worker's write machinery). WorkerWiring supplies the seams it varies —
  // `httpFetch`, the proxy-routed `multikinoFetch` / `biletynaFetch`, and Helios's REST date — and
  // wraps each raw scraper in RetryingCinemaScraper (retry) + UptimeRecordingScraper
  // (record the outcome) for production ticks.
  lazy val cinemaScraperCatalog = new CinemaScraperCatalog(
    // Kino Kryterium (bilety.ck105.koszalin.pl) times out our Fly egress IP AND
    // every Decodo proxy IP at the TCP layer, so a direct scrape came back empty
    // → a permanent white /uptime bar. Only Zyte's true-residential network
    // reaches it, so route it straight through Zyte (the Decodo proxy can't help).
    services.cinemas.CinemaEgress(httpFetch, multikino = multikinoFetch, biletyna = biletynaFetch, zyte = zyteFetch,
      flicks = flicksFetch, vue = vueFetch, vista = odeonFetch, odeonBearer = odeonAuthHarvester, curzonBearer = curzonAuthHarvester),
    venueClock,
    // Mongo-backed chain detail cache so Helios / Cinema City detail is deduped
    // across worker servers, not just within one process: one `detail_cache` collection for
    // every chain, each document expiring on its own chain's TTL (see the class doc).
    (chain, h, ttl) => new MongoCachingDetailFetch(h, mongoConnection.database, ttl, services.DetailCacheChain(chain),
      workerMetrics.ttlIndexMismatches, clock),
    titles = titleNormalizer,
    // a venue's last stored listing: the facts a failed second-feed read keeps lending (SecondFeedFacts), read only then
    lastListing = cinema => scrapeArchive.read(cinema).map(_.fold(Seq.empty[models.CinemaMovie])(_.films)),
    // a shared feed's read runs where a timed scrape does: off the asking scrape (virtual threads), inline in the harness
    backgroundLoads = adaptiveTimeoutExecutor)

  /** THIS country's slice of the global catalog, every city included — what every
   *  consumer below walks. `cinemaScraperCatalog.all` spans every country; a wiring
   *  that iterates it builds, tags or fetches for venues it does not serve (the
   *  Cineworld detail enricher in every country's worker, f4c7ac583; every country's
   *  venues tagged into each country's /uptime). Narrowed further by
   *  [[scrapeCities]] where only the scraped subset matters. */
  lazy val countryScrapers: Seq[CinemaScraper] =
    country.cities.flatMap(c => cinemaScraperCatalog.byCity.getOrElse(c, Nil))

  // This country's own cities — the default scrape set. A country wiring only
  // ever scrapes its own cities (never another country's), so the default is
  // `country.cities`, not the global `City.all` union. KINOWO_SCRAPE_CITIES only
  // NARROWS within that set (e.g. to shed load if the worker throttles/OOMs).
  protected def scrapeCitiesDefault: Set[CitySlug] = country.cities.map(_.slug).toSet
  // `protected def` so test wirings can pin the set independently.
  protected def scrapeCities: Set[CitySlug] =
    configuration.scrapeCitySlugs.fold(scrapeCitiesDefault)(_.value)

  // Which day each venue is on, asked per scrape in the venue's own zone (Poland's is
  // the date Helios bakes into its REST URLs). Fixture-replay wirings pin it to the
  // capture day.
  protected def venueClock: models.VenueClock =
    new models.VenueClock(clock)

  // Upper bound on how many times a cinema scrape is attempted before giving up.
  // Each scraper declares its own `maxFetchAttempts` (default 3; a flaky upstream
  // like GCF raises it) and the wrap below takes the smaller of that and this
  // ceiling. Production leaves the ceiling generous so a cinema's own value wins;
  // fixture-replay test wirings drop it to 1 — a missing fixture is a PERMANENT
  // miss, so retrying just multiplies the fixture-server boot time (backoff per
  // fixture-less cinema, which with the full 40+-city catalogue blows past the CI
  // port-file ceiling).
  protected def scrapeAttemptCeiling: Int = 6

  // ── Filmweb fallback ────────────────────────────────────────────────────────
  // Each non-chain venue whose own scraper throws or comes back empty is served
  // from Filmweb instead (SourceFallbackScraper), and the swap is recorded for
  // the /uptime/fallback page. Each cinema's Filmweb id is resolved once at boot
  // (one GET per town the roster names, ~300, ~13s at 5-way concurrency), guarded so a network/resolver failure yields no
  // fallback rather than a boot failure, and is resolved again 30 minutes on; cinemas Filmweb doesn't list simply have
  // no fallback available. Test wirings pin this empty so fixture replay never
  // resolves or fetches Filmweb live (see TestWiring). A country whose Filmweb path
  // is off gets no Filmweb wrapper at all (`recordingScraper`), not merely an empty map. The agreement stage reads the
  // same ids for each venue's Filmweb programme (`AgreementWiring.filmwebProgrammes`).
  def filmwebFallbackIds: Map[Cinema, FilmwebCinemaId] = filmwebIdLookup.current

  // A failed resolve (Filmweb's town list unread, a network failure) is logged and tried again after a while,
  // never kept: it once left every Filmweb fallback off for the process's life, with nothing said.
  private lazy val filmwebIdLookup: tools.RetriedLookup[Map[Cinema, FilmwebCinemaId]] =
    new tools.RetriedLookup("Filmweb cinema id resolve",
      () => if (!filmwebEnabled) Map.empty
            else new FilmwebCinemaIdResolver(httpFetch).resolveAllOrThrow()
              .flatMap(r => r.filmwebId.map(r.cinema -> _)).toMap,
      fallback = Map.empty, retryAfter = scala.concurrent.duration.FiniteDuration(30L, java.util.concurrent.TimeUnit.MINUTES), clock)

  protected def filmwebFallbackFor(cinema: Cinema): Option[CinemaScraper] =
    filmwebFallbackIds.get(cinema).map(id =>
      new FilmwebShowtimesClient(httpFetch, id, cinema))

  lazy val filmwebFallbackStore: FallbackStore =
    new MongoFallbackStore(mongoConnection.database, stopwatch)

  // The per-cinema scraper-client marker ("shared:<Client>" / "custom:<Client>"),
  // derived once from this country's slice of the catalog — the whole catalog tagged
  // every country's venues (thousands of US/UK/DE/ES rows) into each country's
  // /uptime tag store at boot. Shared by the boot reconcile and the per-event
  // retag so the FtFW tag is layered on top of — never instead of — the marker.
  protected lazy val clientMarkers: Map[String, String] =
    CinemaClientMarkers.markers(countryScrapers)

  // The per-cinema public source-page URL ("url:<https…>"), derived once from
  // this country's slice alongside the client marker (off the whole catalog, every
  // non-Polish worker resolved Poland's Filmweb links over HTTP at boot) so the /uptime page can link each
  // cinema name to the page we scrape. Rides the same tag channel. Filmweb-backed
  // venues are upgraded from their `/cinema/-<id>` fallback to the canonical,
  // browser-renderable `/showtimes/<City>/<Name>-<id>` page, resolved once from
  // Filmweb's /info at boot (city + name aren't in our model); tolerant, so a
  // venue whose resolve fails keeps the fallback.
  protected lazy val sourceUrls: Map[String, String] =
    CinemaClientMarkers.sourceUrls(countryScrapers) ++ new SourceUrlResolution(sourceUrlPool).resolveAll(countryScrapers)

  // Bounded: five at a time keeps the boot's canonical-link resolve well under Filmweb's soft limits.
  private lazy val sourceUrlPool =
    managedResources.executor("source urls")(DaemonExecutors.boundedEC("source-urls", 5))

  // Fired on each ENTER / PROBE_FAILED / RECOVERED / UNCOVERED transition: alerts on the
  // page-worthy ones (FallbackAlert: a spell a day old, its recovery, and UNCOVERED) when
  // Telegram is configured, and (re)writes the cinema's /uptime tags so the FtFW chip appears
  // on ENTER and clears on RECOVER. `state.active` is the post-transition truth
  // (put() runs before onEvent), so no store round-trip is needed.
  // A peer listing's empty spell is not paged (FallbackAlert): `primaryIsPeerListing` comes from the venue's FallbackPlan.
  private def fallbackOnEvent(primaryIsPeerListing: Boolean): (FallbackState, FallbackEvent) => Unit =
    (state, event) => {
      val opening = models.Cinema.byDisplayName.get(state.cinema).fold[models.Opening](models.Opening.YearRound)(_.opening)
      val message = if (primaryIsPeerListing) FallbackAlert.peerMessageFor(state, event, opening) else FallbackAlert.messageFor(state, event, opening)
      message.foreach(fallbackPager(FallbackAlert.kindOf(event)))
      uptimeMonitor.tagService(state.cinema, CinemaClientMarkers.tagsFor(clientMarkers.get(state.cinema), sourceUrls.get(state.cinema), Some(state)))
    }

  // This country's cinemas whose ONLY scraper reads Filmweb's listing — served by Filmweb by
  // design, not as a fallback. Feeds the FilmwebDropAlerter (a Filmweb-only venue
  // going empty means migrate it to an own-site scraper).
  lazy val filmwebOnlyCinemas: Set[String] =
    countryScrapers.groupBy(_.cinema)
      .collect { case (c, scrapers) if scrapers.nonEmpty && scrapers.forall(_.listingFeed == ListingFeed.Filmweb) =>
        c.displayName }
      .toSet

  lazy val cinemaScrapers: Seq[CinemaScraper] =
    scopedScrapers
      .filterNot(_.awaitingSource) // a retired source's venue is never scheduled: kept, not scraped
      .map { raw =>
        val retried = new RetryingCinemaScraper(raw, tools.Sleep.inMillis(sleep), maxAttempts = math.min(raw.maxFetchAttempts, scrapeAttemptCeiling))
        // A chunked cinema is scraped via the task fan-out (ScrapeCinemaHandler
        // routes it to ChunkScrapePlanner) and its outcome is recorded at the
        // reduce step, so it skips the per-scrape AdaptiveTimeout — each chunk is
        // already its own bounded task. Everything else is bounded here: the whole
        // scrape (retries included) to an adaptive per-host-and-venue budget, OUTSIDE retry
        // but INSIDE the uptime recorder so a cut surfaces as a normal failure.
        val inner: CinemaScraper =
          if (raw.chunkedScraper.isDefined) retried
          else new AdaptiveTimeoutScraper(retried, hostScrapeStats, adaptiveTimeoutExecutor)
        recordingScraper(inner, FallbackEligibility.eligible(raw))
      }

  /** The venues whose listings the identity model and projection read: every venue of the scraped cities, those
   *  [[cinemaScrapers]] scrape and those awaiting a source ([[CinemaScraper.awaitingSource]]), whose stored listings
   *  are kept (the owner, 2026-12-03: "retire flicks but keep the cinemas data"). */
  lazy val liveCinemas: Seq[Cinema] = scopedScrapers.map(_.cinema)

  /** The catalog's scrapers of the cities this worker scrapes, in city order: those awaiting a source among them. */
  private def scopedScrapers: Seq[CinemaScraper] =
    country.cities.filter(c => scrapeCities(c.slug)).flatMap(c => cinemaScraperCatalog.byCity.getOrElse(c, Nil))

  /** Cinema → its flicks.us slug, for US chain venues whose own-site scraper is the
   *  primary and flicks is the aggregator FALLBACK (the mirror of the Polish
   *  own-site→Filmweb arrangement; no UK venue has one since flicks.co.uk was retired,
   *  2026-12-03). Keyed by cinema so it applies whether the primary is a plain or a
   *  chunked chain scraper. */
  protected def flicksFallbackSlugs: Map[Cinema, ChainFlicksFallback.FlicksFallback] =
    cinemaScraperCatalog.flicksFallbackSlugs

  /** Cinema → its fallback chain, for German venues read from more than one source. */
  protected def germanFallbackFeeds: Map[Cinema, Seq[GermanFeed]] =
    cinemaScraperCatalog.germanFallbackFeeds

  /** The German venues whose primary is an aggregator, a peer of its fallback chain. */
  protected def germanAggregatorPrimaries: Set[Cinema] =
    cinemaScraperCatalog.germanAggregatorPrimaries

  /** Cinema → the SensaCine theaterId its fallback reads, for Spanish venues whose primary
   *  is taquilla.com or Artesiete's own page. */
  protected def spanishSensacineFallback: Map[Cinema, WebediaTheaterId] =
    cinemaScraperCatalog.spanishSensacineFallback

  /** A venue's fallback: the feed that serves it once its own scrape keeps failing. */
  private final case class FallbackPlan(
    name:   String,                        // "Flicks", "Kinoprogramm", "Filmweb" — the /uptime label + Telegram text
    ref:    () => Option[String],          // the feed's per-venue handle, for the status page's link
    client: () => Option[CinemaScraper],
    after:  FallbackAfter,
    primaryIsPeerListing: Boolean = false  // the primary is an aggregator like the fallback: its empty spells don't page
  )

  /** Which fallback a venue gets, if any — the ONE decision both [[recordingScraper]]
   *  and [[venuesPagedElsewhere]] read, so they cannot disagree about who is covered:
   *   - a US chain venue → Flicks, on the market its catalogue entry names (flicks.us);
   *   - a German venue another source lists → its fallback chain (Filmstarts, kinoheld,
   *     kinoprogramm.com… in the order `GermanSources` keeps), served by the first link
   *     that lists a showtime, once its primary has failed [[GermanFailedRuns]] SEPARATE
   *     runs: German venues are scraped ~10-hourly, so a 6h window would hand over on the
   *     second failure;
   *   - a Spanish venue read off taquilla.com or Artesiete's own page → SensaCine, where it
   *     was read before, once its primary has failed [[SpanishFailedRuns]] separate runs (the 7-hourly sweep has
   *     the same 6h-window problem);
   *   - an eligible single venue in a Filmweb country (Poland) → Filmweb. Outside
   *     Poland Filmweb lists nothing, so a wrapper there could only page "Filmweb has
   *     nothing to serve" for a venue it never could have covered. */
  private def fallbackFor(cinema: Cinema, eligible: Boolean): Option[FallbackPlan] = {
    val sixHours = FallbackAfter.FailingFor(SourceFallbackScraper.DefaultFallbackAfter)
    flicksFallbackSlugs.get(cinema).map { case ChainFlicksFallback.FlicksFallback(market, slug) =>
      // The market comes from the map, not a constant: a US chain venue's fallback
      // lives on flicks.us, and looking it up on flicks.co.uk would just 404.
      FallbackPlan("Flicks", () => Some(slug.value), () => Some(FlicksClient.forVenue(flicksFetch, cinemaScraperCatalog.flicksFilmPages, slug, cinema, market, venueClock)), sixHours)
    }.orElse(germanFallbackFeeds.get(cinema).map { feeds =>
      // Named after its links ("Filmstarts → Kinoprogramm"), so a lone kinoprogramm.com
      // fallback keeps the "Kinoprogramm" its stored state carries.
      FallbackPlan(feeds.map(_.label).mkString(" → "), () => feeds.headOption.map(_.ref),
        () => Some(feeds.map(cinemaScraperCatalog.germanFeedScraper(_, cinema)) match {
          case Seq(only)         => only
          case Seq(first, rest*) => new FirstAnsweringScraper(first, rest)
        }),
        FallbackAfter.FailedRuns(GermanFailedRuns), primaryIsPeerListing = germanAggregatorPrimaries(cinema))
    }).orElse(spanishSensacineFallback.get(cinema).map { theaterId =>
      FallbackPlan("SensaCine", () => Some(theaterId.value),
        () => Some(cinemaScraperCatalog.sensacineScraper(theaterId, cinema)), FallbackAfter.FailedRuns(SpanishFailedRuns))
    }).orElse(Option.when(eligible && filmwebEnabled)(
      FallbackPlan("Filmweb", () => filmwebFallbackIds.get(cinema).map(_.toString), () => filmwebFallbackFor(cinema), sixHours)))
  }

  /** Separate failed runs of its primary before a German venue hands over to its fallback
   *  chain: several, so one bad scrape — or two — rides out on the last good listing. */
  private val GermanFailedRuns = 3

  /** Separate failed runs of its own source before a Spanish venue hands back to SensaCine:
   *  two, so one bad scrape rides out on the last good listing. */
  private val SpanishFailedRuns = 2

  /** Wrap a scrape source with the outcome recorder + its fallback source
   *  ([[fallbackFor]]), or the plain uptime recorder when it has none. One
   *  source-neutral [[SourceFallbackScraper]] serves every feed. Extracted so the
   *  chunked reduce step (`publishScrape`) records uptime + falls back exactly like a
   *  live scrape. Both wrappers run on the wiring's [[clock]], the one `uptimeMonitor`
   *  stamps buckets with, so the fixture harness's pinned day judges its own corpus. */
  private[wiring] def recordingScraper(inner: CinemaScraper, eligible: Boolean): CinemaScraper =
    fallbackFor(inner.cinema, eligible).fold[CinemaScraper](
      new UptimeRecordingScraper(inner, uptimeMonitor, scrapeOutcomeListener, clock)
    )(plan =>
      new SourceFallbackScraper(inner,
        fallback = () => plan.client().map(boundedFallback), fallbackName = plan.name, fallbackRef = plan.ref,
        uptimeMonitor, filmwebFallbackStore, now = () => clock.instant(),
        fallbackAfter = plan.after, onEvent = fallbackOnEvent(plan.primaryIsPeerListing)))

  /** The venues another alert already pages for when their page is gone: those with
   *  a fallback (`SourceFallbackScraper` pages UNCOVERED) and the Filmweb-only ones
   *  (`FilmwebDropAlerter`). [[GoneVenueAlertingArchive]] pages for the rest. */
  lazy val venuesPagedElsewhere: Set[String] =
    closureCandidates.filterNot(_.pagedWhenGone).map(_.cinema.displayName).toSet ++ filmwebOnlyCinemas

  /** Every scraped venue, with whether [[fallbackFor]] gives it a fallback feed — what
   *  [[services.closure.ClosureSweep]] needs to judge it closed — and whether
   *  [[GoneVenueAlertingArchive]] pages its gone page, so the sweep does not page that again. */
  lazy val closureCandidates: Seq[services.closure.ClosureCandidate] =
    countryScrapers.map { s =>
      val candidate =
        if (fallbackFor(s.cinema, FallbackEligibility.eligible(s)).isDefined) services.closure.ClosureCandidate.withFallback
        else if (filmwebOnlyCinemas(s.cinema.displayName)) services.closure.ClosureCandidate.filmwebOnly
        else services.closure.ClosureCandidate.primaryAlone
      candidate(s.cinema, s.sourceUrl)
    }

  /** Rolling per-host and per-venue scrape-duration stats backing the adaptive scrape timeout.
   *  In-memory by design — it adds no Mongo write load (the throttle this guards
   *  against IS write/CPU pressure) and rebuilds within a few refresh ticks. */
  lazy val hostScrapeStats: HostScrapeStats = new HostScrapeStats()

  /** Fallback fetches' own duration stats: a fallback feed walks a venue's whole programme in
   *  one call (a Flicks fallback, every day tab in turn, through the shared pace gate), so it
   *  is held to minutes, not the per-host seconds a primary scrape gets. */
  lazy val fallbackScrapeStats: HostScrapeStats = new HostScrapeStats(floor = 1.minute, ceiling = 10.minutes)

  /** A fallback feed bounded like a primary scrape — cut and interrupted past its adaptive
   *  budget, so a stalling feed fails the fallback instead of holding the scrape's slot. */
  private def boundedFallback(fallback: CinemaScraper): CinemaScraper =
    new AdaptiveTimeoutScraper(fallback, fallbackScrapeStats, adaptiveTimeoutExecutor)

  /** Runs each scrape so [[AdaptiveTimeoutScraper]] can time it out and interrupt
   *  it. Virtual threads (cheap, daemon) in production; the test harness
   *  overrides this with a caller-runs executor to stay deterministic. */
  protected lazy val adaptiveTimeoutExecutor: ExecutorService =
    managedResources.executor("adaptive timeout")(DaemonExecutors.virtualThreadEC("adaptive-timeout"))

  // ── Task queue (scrape scheduling) ──────────────────────────────────────────
  // Hold the first scrape back from boot so the cold-boot scrape burst doesn't
  // pile onto the cache hydrate and drain the shared-CPU credit balance to zero.
  // The ScrapeReaper's first tick enqueues every stale cinema (all of them on a
  // cold boot) for the TaskWorker to drain at once.
  def initialScrapeDelay: ScrapeInitialDelay = configuration.scrapeInitialDelay(ScrapeInitialDelay(45.seconds))

  // Cap on stale cinemas enqueued per reaper tick. A cold boot (or a long backlog)
  // would otherwise queue every cinema at once and let the TaskWorker pool drain
  // flat-out for minutes, exhausting the shared-CPU credit balance — the boot-storm
  // throttle spike. ~25/min drains inside the 1-min tick, leaving idle gaps for
  // credit to recover; the backlog clears over a handful of ticks. Tune down if a
  // restart still throttles, up once Mongo/CPU have headroom. Default sized in
  // ScrapeCadence (≥1.5× the steady-state due rate at the freshness window).
  def maxScrapeEnqueuePerTick: ScrapeMaxEnqueuePerTick =
    configuration.scrapeMaxEnqueuePerTick(ScrapeMaxEnqueuePerTick(ScrapeCadence.MaxEnqueuePerTick))

  // Cinema scraping is driven by a durable Mongo task queue: the ScrapeReaper
  // enqueues each cinema at most once per freshness window, and the TaskWorker
  // scrapes it (skipping if a concurrent run already refreshed it).

  // The shared scrape core, injected into ScrapeCinemaHandler: every scrape archived and handed to the
  // identity intake. The archive is wrapped to hand each landing to the content census, and to the
  // copied-feed detector (where one runs), and once more, outermost, to page for a gone venue nothing
  // else pages for.
  lazy val cinemaScrapeRunner = new CinemaScrapeRunner(identityListingIntake, clock,
    new GoneVenueAlertingArchive(
      copiedFeedDetector.foldLeft(cinemaContentCensus.watching(scrapeArchive))(new services.cinemas.roster.CopiedFeedArchive(_, _)),
      venuesPagedElsewhere,
      fallbackPager(services.alerts.TelegramAlertKind.GoneVenue)),
    completeness = workerMetrics.listingIncomplete.recorderFor(country.code))

  /** Every cinema's last consolidated scrape, kept for replay/repopulate. One row
   *  per cinema in THIS country's database, replaced on each successful scrape. */
  lazy val scrapeArchive: ScrapeArchiveRepository = new MongoScrapeArchiveRepository(mongoConnection.database,
    daysUnread = workerMetrics.identityAgreement.daysUnread(country.code, "archive"))

  // ONE policy across every scrape path (plain, chunked plan, chunked reduce) so a
  // venue's failure streak is counted once and every terminal outcome advances the
  // due schedule by the same rule. See ScrapeFreshnessPolicy for why a broken venue
  // MUST eventually be stamped: un-stamped venues sort first in the reaper's
  // oldest-first order and otherwise camp on the whole per-tick budget forever.
  lazy val scrapeFreshnessPolicy    = new ScrapeFreshnessPolicy(freshnessStore, venueCadence = Some(venueCadenceStore), clock = clock,
    proxyParking = proxyParking)

  // Venues that failed on the residential proxy while its probe said it was down, parked on that cause and released
  // the moment the probe passes again — see ProxyParking. None where there is no proxy.
  lazy val proxyParking: Option[ProxyParking] = residentialProxyProbe.map(new ProxyParking(_, clock))

  // The recovery check: every ProbeInterval, while anything is parked on the proxy, probe it; when it passes, every
  // venue parked on it is due at once (drained by the reaper at its usual cap). Not claimed across machines — the
  // parked set is this process's own, so every process checks its own.
  lazy val proxyParkingRecovery: Option[ClaimedPeriodicTask] = proxyParking.map { _ =>
    managedResources.stopping(new ClaimedPeriodicTask("proxy-parking-recovery", () => {
      val released = scrapeFreshnessPolicy.releaseRecoveredProxy()
      workerMetrics.parkedScrapes.recordUnparked(country.code, ProxyParking.Cause.ResidentialProxyDown, released)
      tools.TickRun.Completed
    }, ProxyParking.ProbeInterval, ProxyParking.ProbeInterval, AlwaysClaimScheduledRunStore, clock, ticks, threadPools = threadPools))
  }

  /** Report this country's parked venues on `kinowo_worker_scrapes_parked`, and start the proxy's recovery check. */
  def startProxyParking(): Unit = {
    workerMetrics.parkedScrapes.watch(country.code, () => scrapeFreshnessPolicy.parkedByCause)
    proxyParkingRecovery.foreach(_.start())
  }

  // Each cinema's recent scrape costs, recorded by the handler (plain) and the chunk
  // planner (fan-out) and read by `scrapePhasePlanner` to space the scrape schedule.
  lazy val scrapeCostStore: ScrapeCostStore =
    mongoConnection.database.fold[ScrapeCostStore](new InMemoryScrapeCostStore)(new MongoScrapeCostStore(_))
  // What each venue is expected to cost: its measured mean, else the country's median,
  // else the configured prior. Read by the reaper's admission and the phase plan alike.
  lazy val scrapeCostEstimates = new ScrapeCostEstimates(scrapeTasksPerVenue)
  lazy val scrapePhasePlanner = managedResources.stopping(new ScrapePhasePlanner(
    cinemaScrapers.map(s => ScrapeFreshnessPolicy.scrapeKey(s.cinema)), scrapeCostStore, venueCadenceStore.periodFor, scrapePhases,
    scrapeCostEstimates, ticks, threadPools = threadPools))

  /** What the scrape archive says about each venue's page — the same archive the runner writes: it is what
   *  says whether a venue is merely failing or has 404'd for over a day. */
  lazy val gonePageScrapePolicy: GonePageScrapePolicy = new GonePageScrapePolicy(scrapeArchive)
  /** The venues due a scrape: what the reaper enqueues from and the handler re-checks a task by. */
  lazy val dueScrapes: DueScrapes = new DueScrapes(cinemaScrapers, freshnessStore, scrapeDueWindow, chunkRunInFlight)
  lazy val scrapeCinemaHandler = new ScrapeCinemaHandler(
    cinemaScrapers.map(s => ScrapeCinemaHandler.scraperKey(s.cinema) -> s).toMap, dueScrapes,
    new PlainCinemaScrape(cinemaScrapeRunner, scrapeFreshnessPolicy, gonePageScrapePolicy, scrapeCostStore, stopwatch),
    Some(chunkScrapePlanner), gonePageScrapePolicy, scrapeFreshnessPolicy, clock)

  // Post-boot enqueue ramp window: after a restart, ramp the per-tick scrape cap up
  // over this long instead of enqueuing the full `maxScrapeEnqueuePerTick` from the
  // first tick, so the whole-corpus backlog drains gradually (pool idles → the just-
  // reset CPU-credit balance rebuilds) rather than pinning the pool flat-out and
  // re-draining credit — the residual boot-storm spike. See ScrapeAdmission.bootRamp.
  def scrapeBootRamp: ScrapeBootRamp = configuration.scrapeBootRamp(ScrapeBootRamp(5.minutes))
  // How many staggered sub-slices each healthy reaper tick spreads its due batch
  // over the 1-min interval, so the batch's scrape parses don't clump into a single
  // CPU spike that floors the CPU-credit balance (the parse-wave burst). Same total
  // work and freshness; only the enqueue timing is staggered. Sized in ScrapeCadence;
  // 1 disables the spread. See ScrapeTick.enqueueSpread.
  def scrapeEnqueueSpreadSlices: ScrapeEnqueueSpreadSlices =
    configuration.scrapeEnqueueSpreadSlices(ScrapeEnqueueSpreadSlices(ScrapeCadence.EnqueueSpreadSlices))
  // Ceiling on outstanding scrape TASKS, the bound that survives the healthy path —
  // the per-tick caps above count VENUES, which on a chunked country understates the
  // work by the fan-out factor. Sized in ScrapeCadence. See ScrapeAdmission's parameter.
  def maxOutstandingScrapeTasks: ScrapeMaxOutstandingTasks =
    configuration.scrapeMaxOutstandingTasks(ScrapeMaxOutstandingTasks(ScrapeCadence.MaxOutstandingScrapeTasks))
  // What a venue costs in scrape tasks BEFORE any is measured — the prior under
  // `scrapeCostEstimates`. Per country because the fan-out is a property of that
  // country's scrapers. Default 1 (unchunked).
  def scrapeTasksPerVenue: ScrapeTasksPerVenue = configuration.scrapeTasksPerVenue(ScrapeTasksPerVenue(1))
  /** How often the scrape reaper ticks. */
  def scrapeReaperInterval: ScrapeReaper.TickInterval = ScrapeReaper.TickInterval(1.minute)
  /** What a scrape-reaper tick may admit: it reads the SAME spread the chunk planner staggers a venue's fan-out by. */
  lazy val scrapeAdmission: ScrapeAdmission = new ScrapeAdmission(cinemaScrapers.size, scrapeDueWindow.period,
    scrapeReaperInterval.value, maxEnqueuePerTick = maxScrapeEnqueuePerTick, bootRamp = scrapeBootRamp,
    maxOutstandingScrapeTasks = maxOutstandingScrapeTasks, costs = scrapeCostEstimates, chunkSpread = scrapeChunkSpread)
  lazy val scrapeReaper = {
    val scheduler = threadPools.scheduler("scrape-reaper")
    val interval  = scrapeReaperInterval
    val due       = dueScrapes
    val tick      = new ScrapeTick(due, scrapeAdmission, new ScrapeEnqueuer(taskQueue, scrapeAdmission, clock), interval.value,
      scrapeEnqueueSpreadSlices, ticks, scheduler)
    managedResources.stopping(new ScrapeReaper(due, tick, interval, initialDelay = initialScrapeDelay,
      runStore = scheduledRunStore, clock = clock, scheduler = scheduler, ticks = ticks))
  }
}
