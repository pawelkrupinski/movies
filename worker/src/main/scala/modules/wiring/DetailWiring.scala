package modules.wiring

import scala.concurrent.duration.DurationInt

import services.cinemas.common.DetailEnricher
import services.tasks.ClaimedEnqueueReaper
import services.venuepages.{DetailPages, DetailReaper, DetailRowLanding, DetailSchedule, EnrichDetailsWork, LandedPages, ReadVenuePageWork,
  RecordedPageReader, VenuePageReader}
import settings.{DetailMaxEnqueuePerTick, DetailTickInterval}


/** Deferred per-film detail: the cinemas that scrape BARE and fill their detail
 *  through EnrichDetails queue tasks, the handler that fetches it, and the
 *  event-driven enqueuers + periodic reaper that put those tasks on the queue. */
trait DetailWiring { self: WorkerWiring =>
  private val NoInitialDelay = 0.seconds

  // Cinemas that defer their per-film detail (implement DetailEnricher) scrape
  // BARE; their detail is filled via EnrichDetails queue tasks. Indexed by
  // detailGroup for the handler (task → fetch); the per-cinema enqueuers and
  // reaper iterate the list directly.
  //
  // Scoped to `countryScrapers`, this country's slice, exactly like `ScrapeWiring.cinemaScrapers` —
  // `cinemaScraperCatalog.all` is the GLOBAL catalog across every country, and
  // this list is actively WALKED (the reaper enqueues off it, the enqueuers
  // subscribe off it), not just looked up by a key this country's own rows
  // happen to carry. Left unscoped, every country's worker built a chain-wide enricher for another country's chain
  // and recorded its fetch outcomes under that chain's /uptime service name (a UK chain's, on Poland's own page).
  lazy val detailEnrichers: Seq[DetailEnricher] =
    countryScrapers.collect { case de: DetailEnricher => de }

  /** What the identity reads a listing's page through ([[services.cinemas.common.PageReaders]]): every market-wide reader,
   *  whatever venue reads what -- Flicks' over its STORED pages only, never a fetch -- and each venue's own enricher. */
  lazy val identityPageReaders: Seq[services.cinemas.common.PageReader] =
    cinemaScraperCatalog.pageReaders(identityFlicksPages) ++ detailEnrichers

  /** The pages Flicks' market readers read: the STORED ones only. A replay reads its recording's instead. */
  protected def identityFlicksPages: _root_.tools.HttpFetch = cinemaScraperCatalog.flicksStoredPages

  /** The enrichers that still ask for pages: every one but a retired source's (`awaitingSource`), whose pages are no
   *  longer requested (the owner, 2026-12-05, flicks.co.uk: 970 of 970 reads a Cloudflare challenge). A retired
   *  source's enricher stays in [[detailEnrichers]], which the identity reads its stored pages through. */
  lazy val pageFetchingEnrichers: Seq[DetailEnricher] =
    countryScrapers.filterNot(_.awaitingSource).collect { case de: DetailEnricher => de }

  /** Each page-fetching enricher by the detail group a task names: a task of a retired source's group is dropped. */
  lazy val detailEnrichersByGroup: Map[String, DetailEnricher] = pageFetchingEnrichers.map(de => de.detailGroup -> de).toMap
  // The shared detail due schedule over `detailDueWindow`, an eager member of the root: the SAME instance backs the
  // reaper (enqueue gate) and the handler (pickup gate) so they agree on "due" — see [[services.tasks.DueWindow]].
  lazy val detailSchedule = new DetailSchedule(taskQueue, freshnessStore, detailDueWindow)
  /** Every venue page a task reads: into venue_pages, stamped and announced on `bus`, and recorded on /uptime. */
  def detailPageReader(bus: services.events.EventBus): RecordedPageReader =
    new RecordedPageReader(new VenuePageReader(venuePageStore, detailSchedule, event => bus.publish(event), clock), uptimeMonitor)
  lazy val enrichDetailsHandler = new EnrichDetailsWork(detailEnrichersByGroup, detailSchedule, detailPageReader(eventBus),
    new DetailRowLanding(movieCache, new LandedPages(venuePageStore, country.language), screeningTokens), clock)
  /** Reads a venue page into venue_pages for a listing no film row holds yet (a cut-over country's wait). */
  lazy val readVenuePageHandler = new ReadVenuePageWork(detailEnrichersByGroup, detailPageReader(eventBus), detailSchedule, clock)
  // The detail reaper enqueues every due fetch, phase-spread + capped so a re-key cohort trickles
  // instead of dumping (~1k EnrichDetails in one tick, which pinned the shared-CPU credit). Same
  // lever as the scrape/rating reapers.
  def maxDetailEnqueuePerTick: DetailMaxEnqueuePerTick = configuration.detailMaxEnqueuePerTick(DetailMaxEnqueuePerTick(50))
  // How often the detail reaper wakes to enqueue the now-due slice (the spread
  // granularity). Finer = flatter per-minute `EnrichDetails` trickle on the
  // `kinowo_worker_tasks` panel, at the cost of cheap in-memory corpus scans.
  // Default 1min (≈360 ticks per 6h).
  def detailTickInterval: DetailTickInterval =
    configuration.detailTickInterval(DetailTickInterval(DetailReaper.DefaultTickInterval))
  lazy val detailReaper = new DetailReaper(movieCache, detailSchedule,
    // The model reads every listing's page.
    new DetailPages.PerPage(pageFetchingEnrichers), maxEnqueuePerTick = maxDetailEnqueuePerTick, clock = clock)
  // Its schedule, only for a country with a deferred cinema: a tick every `detailTickInterval`, one machine a window,
  // held until the detail stamps hydrated.
  lazy val detailReaperSchedule: Option[ClaimedEnqueueReaper] = managedResources.stoppingEach(
    Option.when(pageFetchingEnrichers.nonEmpty)(new ClaimedEnqueueReaper(DetailReaper.Occurrence, () => detailReaper.run(),
      detailTickInterval.value, initialDelay = NoInitialDelay, scheduledRunStore, clock, ticks = ticks, threadPools = threadPools,
      ready = () => detailReaper.ready, recordedAs = Some(DetailReaper.Tick))))
}
