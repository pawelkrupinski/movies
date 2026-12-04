package modules.wiring

import scala.concurrent.duration.DurationInt

import services.cinemas.common.DetailEnricher
import services.tasks.ClaimedEnqueueReaper
import services.venuepages.{DetailPages, DetailReaper, DetailRowLanding, DetailSchedule, EnrichDetailsHandler, LandedPages, ReadVenuePageHandler,
  RecordedPageReader, VenuePageReader}
import settings.{DetailMaxEnqueuePerTick, DetailTickInterval}


/** Deferred per-film detail: the cinemas that scrape BARE and fill their detail
 *  through EnrichDetails queue tasks, the handler that fetches it, and the
 *  event-driven enqueuers + periodic reaper that put those tasks on the queue. */
trait DetailWiring { self: WorkerWiring =>

  // Cinemas that defer their per-film detail (implement DetailEnricher) scrape
  // BARE; their detail is filled via EnrichDetails queue tasks. Indexed by
  // detailGroup for the handler (task → fetch); the per-cinema enqueuers and
  // reaper iterate the list directly.
  //
  // Scoped to `countryScrapers`, this country's slice, exactly like `ScrapeWiring.cinemaScrapers` —
  // `cinemaScraperCatalog.all` is the GLOBAL catalog across every country, and
  // this list is actively WALKED (the reaper enqueues off it, the enqueuers
  // subscribe off it), not just looked up by a key this country's own rows
  // happen to carry. Left unscoped, every country's worker built its own
  // `CineworldClient` DetailEnricher/enqueuer/reaper entry and independently
  // recorded chain-wide detail-fetch outcomes under the shared "Cineworld
  // Enrichment" service name — Poland's own /uptime showed it failing
  // (confirmed live via /metrics: `country="pl"` recording real successes/
  // failures for a UK-only chain) even though no Polish cinema is a Cineworld
  // venue.
  // With them, a venue that moved off a source to one reading no page of its own keeps that source's reader for the
  // pages its held listings name (`CinemaScraperCatalog.detailReaders`).
  lazy val detailEnrichers: Seq[DetailEnricher] = cinemaScraperCatalog.detailReaders(countryScrapers)

  /** Each detail enricher by the detail group a task names. */
  lazy val detailEnrichersByGroup: Map[String, DetailEnricher] = detailEnrichers.map(de => de.detailGroup -> de).toMap
  // The shared detail due schedule over `detailDueWindow`, an eager member of the root: the SAME instance backs the
  // reaper (enqueue gate) and the handler (pickup gate) so they agree on "due" — see [[services.tasks.DueWindow]].
  lazy val detailSchedule = new DetailSchedule(taskQueue, freshnessStore, detailDueWindow)
  /** Every venue page a task reads: into venue_pages, stamped and announced on `bus`, and recorded on /uptime. */
  def detailPageReader(bus: services.events.EventBus): RecordedPageReader =
    new RecordedPageReader(new VenuePageReader(venuePageStore, detailSchedule, event => bus.publish(event), clock), uptimeMonitor)
  lazy val enrichDetailsHandler = new EnrichDetailsHandler(detailEnrichersByGroup, detailSchedule, detailPageReader(eventBus),
    new DetailRowLanding(movieCache, new LandedPages(venuePageStore, country.language), screeningTokens), clock)
  /** Reads a venue page into venue_pages for a listing no film row holds yet (a cut-over country's wait). */
  lazy val readVenuePageHandler = new ReadVenuePageHandler(detailEnrichersByGroup, detailPageReader(eventBus), detailSchedule, clock)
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
    new DetailPages.PerPage(detailEnrichers), maxEnqueuePerTick = maxDetailEnqueuePerTick, clock = clock)
  // Its schedule, only for a country with a deferred cinema: a tick every `detailTickInterval`, one machine a window,
  // held until the detail stamps hydrated.
  lazy val detailReaperSchedule: Option[ClaimedEnqueueReaper] = managedResources.stoppingEach(
    Option.when(detailEnrichers.nonEmpty)(new ClaimedEnqueueReaper(DetailReaper.Occurrence, () => detailReaper.run(),
      detailTickInterval.value, initialDelay = 0.seconds, scheduledRunStore, clock, ticks = ticks, threadPools = threadPools,
      ready = () => detailReaper.ready, recordedAs = Some(DetailReaper.Tick))))
}
