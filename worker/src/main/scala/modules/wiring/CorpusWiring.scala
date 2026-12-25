package modules.wiring

import scala.concurrent.duration.DurationInt

import services.corpus.StrandedSideRowsCleanup
import modules.moviestore.{MongoMovies, MovieStoreSources, MovieStoreTuning}
import services.movies.{CaffeineMovieCache, ChangeFeedOptions, CorpusMirror, MovieChangeFeed, MovieChangeStream, MongoScreeningsRepository, MongoSlotsRepository, MovieRepository, ResumeTokenStore, RetiredVenueRows, ScreeningTokens, VenueRoster, ScreeningsRepository, SlotsRepository, UnscreenedCleanup}
import services.titles.TitleNormalizer
import settings.{BootHydrateRetryInterval, CacheRehydrateInterval}

/** ── MovieRecord cache (write-through) ───────────────────────────────────────
 *  The `movies` corpus and its side collections, the write-through cache every
 *  scrape and enrichment writes through, and the per-country title vocabulary
 *  they all key by. */
trait CorpusWiring { self: WorkerWiring =>
  private val DefaultBootHydrateRetry = 1.second
  private val DefaultRehydrateInterval = 6.hours

  // Showtimes split: per-cinema showtimes live in the separate `screenings`
  // collection, not embedded in the (formerly 1-2MB) movies doc the change stream
  // re-decodes on every write. Wiring the screenings repo turns the split on — movies
  // is written without showtimes, reads stitch them from `screenings`. `start()` runs
  // the one-shot backfill before the cache hydrates.
  /** Where this worker's change streams keep their resume positions: the worker is the durable
   *  read-model/cache mirror, so a restart replays events missed while down instead of leaning
   *  on the backstop. */
  lazy val resumeTokens: ResumeTokenStore = ResumeTokenStore.in(mongoConnection.database)

  lazy val screeningsRepository: ScreeningsRepository =
    // Persist the screenings stream's resume token too (like `movies`): a showtime change
    // writes only `screenings`, so without this a restart drops showtime edits made while
    // down and only the full reproject catches them — the gap that kept it non-redundant.
    new MongoScreeningsRepository(mongoConnection.database, resumeTokens = resumeTokens,
      metrics = corpusMetrics, roster = VenueRoster.of(country), writeMetrics = corpusMetrics, decodeFailures = corpusMetrics, stopwatch = stopwatch)
  // Slot split: the per-cinema SourceData lives in `movie_slots`, one row per slot,
  // for the same reason showtimes moved to `screenings` — an UPDATE_LOOKUP change event
  // otherwise carries the whole film document, and those documents queue up on an
  // unbounded executor (one poster URL was resident 10,848 times in the 2026-07-27 UK
  // OOM dump).
  lazy val slotsRepository: SlotsRepository =
    // Its own persisted resume token and its own counters, like `screenings`: a venue's slot
    // lands without a `movies` write whenever the film document is unchanged, so this is the
    // third cursor on the projector and a restart must replay it too.
    new MongoSlotsRepository(mongoConnection.database, resumeTokens = resumeTokens,
      metrics = corpusMetrics.slots, roster = VenueRoster.of(country), writeMetrics = corpusMetrics, decodeFailures = corpusMetrics, stopwatch = stopwatch)
  /** This wiring's country's title rules — the ONE instance every component below
   *  keys through, so a worker running several countries cannot fold one country's
   *  titles with another's. Every component takes its normalizer as a required
   *  argument, so there is no environment-resolved fallback to inherit. */
  lazy val titleNormalizer: TitleNormalizer =
    TitleNormalizer.forCountry(country)

  /** The worker's corpus store, with the change stream its cache and read-model projector watch. */
  lazy val movieRepository: MovieRepository & MovieChangeFeed = MongoMovies.watched(
    MovieStoreSources(
      mongoConnection.database,
      clock,
      normalizer = titleNormalizer,
      screenings = Some(screeningsRepository),
      slots = Some(slotsRepository),
      stopwatch = stopwatch),
    tuning = MovieStoreTuning(writeMetrics = corpusMetrics, decodeFailures = corpusMetrics),
    feed = ChangeFeedOptions(
      changeStreamMetrics = corpusMetrics.movies,
      screeningsMetrics = corpusMetrics,
      slotsMetrics = corpusMetrics.slots,
      changeDebounce = MovieChangeStream.Debounce.forCountry(country),
      resumeTokens = resumeTokens))

  lazy val movieCache: CaffeineMovieCache = managedResources.stopping(
    new CaffeineMovieCache(movieRepository,
      retrigger = enrichmentRetrigger,
      normalizer = titleNormalizer, clock = clock,
      listingIntakeMetrics = corpusMetrics,
      stringPool = workerMetrics.stringPool,
      mirror = movieCacheMirror,
      titleWrites = new tools.concurrent.KeyedSerial[String](threadPools.virtualThreadEC("title-writes"))).bootHydrated())

  /** How [[movieCache]] is kept in step with `movies`: the boot hydrate's retry budget, the
   *  backstop rehydrate's cadence, and the change-stream mirror ([[CorpusMirror]]). */
  lazy val movieCacheMirror: CorpusMirror =
    new CorpusMirror(
      bootHydrateMaxAttempts = configuration.bootHydrateMaxAttempts,
      bootHydrateRetry       = configuration.bootHydrateRetryInterval(BootHydrateRetryInterval(DefaultBootHydrateRetry)),
      cacheMetrics           = corpusMetrics,
      rehydrateInterval      = configuration.cacheRehydrateInterval(CacheRehydrateInterval(DefaultRehydrateInterval)),
      // The boot's other whole-corpus readers take the hydrate's read rather than read it again.
      bootReaders            = Seq(readModelBootStudy),
      ticks                  = ticks,
      threadPools            = threadPools,
      sleep                  = sleep)

  /** Where the scrape guards keep each venue's state (the listing intake's). */
  lazy val scrapeGuardLedger: services.scrapes.ScrapeGuardLedger = new services.scrapes.MongoScrapeGuardLedger(mongoConnection.database)

  // This deployment's badge vocabulary. One instance, shared by every path that
  // writes a `Showtime.format`, so the cache and the two detail-merge paths
  // cannot disagree about how the country spells a voice-over.
  lazy val screeningTokens: ScreeningTokens = ScreeningTokens.of(country)

  // After a merge changes an enrichment's input fields, re-kick that enrichment
  // (per case) as a worker task — clearing its freshness stamp so the tmdbId-keyed
  // dedup doesn't skip the re-fetch. See QueueEnrichmentRetrigger / MergeRetrigger.
  lazy val enrichmentRetrigger = new services.tasks.QueueEnrichmentRetrigger(
    new services.tasks.RetriggerEnqueuer(taskQueue, freshnessStore), services.tasks.RatingSources.forCountry(country), titleNormalizer)

  lazy val unscreenedCleanup = managedResources.stopping(new UnscreenedCleanup(movieCache, movieRepository, scheduler = threadPools.scheduler("unscreened-cleanup"), clock = clock))

  // Daily: side-collection rows filed under a venue this country's roster no longer lists. Weekly, on
  // the same tick: the backstop for rows whose film is gone, which a film's delete carries with it.
  lazy val strandedSideRowsCleanup = managedResources.stopping(new StrandedSideRowsCleanup(movieRepository,
    retiredVenues = () => RetiredVenueRows.sweep(Some(screeningsRepository), Some(slotsRepository),
      VenueRoster.venuesOf(country), now = clock.instant()),
    afterSweeps = () => retiredVenueCensus.sample(),
    strandedDue = StrandedSideRowsCleanup.weekly(scheduledRunStore, clock),
    scheduler = threadPools.scheduler("stranded-side-rows-cleanup"),
    ticks = ticks))

  /** Rating stamps, last attempts and cadence of films gone from the corpus (`OrphanFilmStateSweep`). */
  lazy val orphanFilmStateSweep: services.movies.OrphanFilmStateSweep = new services.movies.OrphanFilmStateSweep(
    Seq("freshness" -> freshnessStore.retention, "enrichment_attempts" -> enrichmentAttemptStore.retention,
      "rating_cadence" -> ratingCadenceStore.retention),
    services.movies.OrphanFilmStateSweep.liveTmdbIds(movieRepository), clock)
  lazy val orphanFilmStateSweepSchedule: services.tasks.ClaimedPeriodicTask = managedResources.stopping(
    new services.tasks.ClaimedPeriodicTask("orphan-film-state-sweep", () => tools.TickRun.completedWhen(orphanFilmStateSweep.sweep().isDefined),
      services.movies.OrphanFilmStateSweep.Interval, WorkerWiring.OrphanSweepInitialDelay, scheduledRunStore, clock, ticks, threadPools))
}
