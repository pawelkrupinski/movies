package modules.wiring

import services.corpus.{CensusGauges, CensusParts, CorpusCensus}
import services.corpus.CorpusCensusMetrics
import services.metrics.worker.RetiredVenueCensus
import services.metrics.worker.{CorpusSeriesBinder, ReadModelSeriesBinder}
import services.tasks.CinemaContentCensus
import services.tasks.CinemaScrapeCensus
import services.tasks.RatingRunCensus
import services.tasks.TaskPipelineBinder

/** This country's slice of the process-wide `/metrics` registry: the
 *  per-country metric binders, the cache-occupancy gauges, and the
 *  off-band censuses (corpus, rating backlog, scrape staleness, content). */
trait MetricsWiring { self: WorkerWiring =>

  // Publish this wiring's cache occupancy under `kinowo_worker_cache_*`.
  def registerCacheMetrics(): Unit = {
    // The resident corpus (unbounded — entries only), the task dedup cache
    // (count-bounded) and the TMDB document caches (byte-bounded; none in memory).
    workerMetrics.registerCache(country.code, "movie_corpus", () => movieCache.occupancy)
    workerMetrics.registerCache(country.code, "task_dedup", () => taskDedupCache.occupancy)
    identityTmdbCacheOccupancies.foreach { case (cache, read) => workerMetrics.registerCache(country.code, cache, read) }
  }

  // Task-pipeline metrics, exposed at /metrics (WorkerMain) and scraped by Fly
  // Prometheus. The queue is wrapped so every enqueue is metered centrally; the
  // TaskWorker reports claims/outcomes/durations via the same object as its
  // `TaskObserver`; the /metrics handler refreshes the queue gauges per scrape.
  // Worker metrics live in the process-wide `workerMetrics` bundle (ONE registry +
  // one set of metric objects, shared across every country's wiring), injected at
  // construction. This wiring holds only the PER-COUNTRY views/samplers that write
  // its own `country="…"` slice; the shared registry is served once by WorkerMain.
  //
  // This country's binders over the shared, registered-once Series (every record tagged with
  // this country): the task pipeline (enqueue/claim/finish), the read-model
  // projection, and the corpus (its writes and its change-stream cursors).
  lazy val taskPipelineMetrics: TaskPipelineBinder     = new TaskPipelineBinder(country.code, workerMetrics.taskSeries.tasks)
  lazy val readModelMetrics: ReadModelSeriesBinder     = new ReadModelSeriesBinder(country.code, workerMetrics.taskSeries.readModel)
  lazy val corpusMetrics: CorpusSeriesBinder           =
    new CorpusSeriesBinder(country.code, workerMetrics.taskSeries.corpusWrites, workerMetrics.taskSeries.changeStreams)
  // THIS country's `movies` census — corpus coverage, per-city films served (overlaid on the web's
  // read-model gauge), per-city upcoming showtimes, the widest film — kept film by film as the
  // cache changes, with no read of its own (see CorpusCensus).
  lazy val corpusCensus: CorpusCensus = managedResources.stopping(
    new CorpusCensus(movieCache, CensusParts.ofFilms(movieCache.normalizer, country.cities, clock),
      new CensusGauges(workerMetrics.corpusGauge, workerMetrics.servedGauge, workerMetrics.showtimesGauge,
        workerMetrics.widestSlotsGauge, workerMetrics.cityOffSeasonGauge, country.code, country.cities), clock,
      CorpusCensusMetrics.prometheus(workerMetrics.corpusCensusIncomplete, country.code), ticks = ticks, threadPools = threadPools))
  // One venue's scraped feed under another's name, told by booking sessions as each scrape lands
  // (CopiedFeedArchive) — it replaced the programme-comparing census the corpus scan used to carry.
  // Only over the venues read through an upstream known to copy feeds; None where there are none.
  lazy val copiedFeedDetector: Option[services.cinemas.roster.CopiedFeedDetector] =
    Some(services.cinemas.roster.CopiedFeedDetector.watchedVenues(countryScrapers)).filter(_.nonEmpty)
      .map(watched => managedResources.stopping(new services.cinemas.roster.CopiedFeedDetector(workerMetrics.copiedFeedPairsGauge, country, watched, threadPools)))
  // Per-site backlog of resolved films whose rating has NEVER run — the never-run
  // latency the first-attempt histogram can't show (see RatingRunCensus).
  lazy val ratingRunCensus: RatingRunCensus = managedResources.stopping(
    new RatingRunCensus(movieCache, freshnessStore, workerMetrics.ratingNotRunGauge, workerMetrics.ratingOldestAgeGauge, country, clock = clock, ticks = ticks, threadPools = threadPools))
  // Worst-case scrape staleness across this country's roster — the cinema that has
  // gone longest without a successful scrape, plus the never-scraped count. Reads
  // the SAME freshness stamps the ScrapeReaper schedules from, so the metric and
  // the scheduler can't disagree about how overdue a cinema is (see CinemaScrapeCensus).
  // The due count reads the reaper's own `scrapeDueWindow`, split direct vs chunked.
  lazy val cinemaScrapeCensus: CinemaScrapeCensus = managedResources.stopping(
    new CinemaScrapeCensus(cinemaScrapers, freshnessStore,
      workerMetrics.scrapeOldestAgeGauge, workerMetrics.scrapeNeverScrapedGauge, workerMetrics.scrapeAgeQuantileGauge,
      workerMetrics.scrapeDueVenuesGauge, scrapeDueWindow,
      cinema => chunkScrapers.contains(services.tasks.ScrapeCinemaHandler.scraperKey(cinema)),
      country, clock = clock, ticks = ticks, threadPools = threadPools))
  // The other half of that picture: cinemas that scrape FINE and produce nothing.
  // A drifted selector keeps its scrape fresh, so the census above reads it as
  // healthy — only the archive remembers when a cinema last had real content.
  lazy val cinemaContentCensus: CinemaContentCensus = managedResources.stopping(
    new CinemaContentCensus(cinemaScrapers, scrapeArchive,
      workerMetrics.contentOldestAgeGauge, workerMetrics.neverContentGauge, workerMetrics.contentStaleVenuesGauge,
      workerMetrics.seasonalNotReopenedGauge, country, clock = clock, ticks = ticks, threadPools = threadPools))
  // Side rows a venue left behind when it was dropped from the roster — nothing serves them and
  // nothing deleted them (Kino Etiuda OBK, 2026-09). The watchdog for the cleanup that should.
  lazy val retiredVenueCensus: RetiredVenueCensus = managedResources.stopping(
    new RetiredVenueCensus(screeningsRepository, slotsRepository, services.movies.VenueRoster.venuesOf(country),
      workerMetrics.retiredVenueRowsGauge, workerMetrics.retiredVenueFutureGauge,
      new services.metrics.worker.RetiredVenueShowtimes(screeningsRepository, country, clock), country, ticks = ticks, threadPools = threadPools))
}
