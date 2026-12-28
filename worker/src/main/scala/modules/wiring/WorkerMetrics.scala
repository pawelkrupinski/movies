package modules.wiring

import io.prometheus.metrics.core.metrics.{Counter, Gauge}
import io.prometheus.metrics.model.registry.PrometheusRegistry
import models.Country
import services.alerts.TelegramNotificationMetrics
import services.corpus.CorpusCensus
import services.agreementasks.IdentityAgreementMetrics
import services.lookupfill.IdentityLookupFillMetrics
import services.identitymodel.IdentityModelGauges
import services.identityprojection.IdentityProjectionGauges
import services.identitystaging.IdentityTakeMetrics
import services.metrics.*
import services.metrics.worker.{EnvGatedFeatureMetrics, HttpBreakerMetrics, JvmVitalsSampler, PaidEgressMetrics, RetiredVenueCensus, StringPoolMetrics, TtlIndexMetrics, WorkerCacheMetrics, WorkerCitySeasonMetrics, WorkerCorpusMetrics, WorkerHttpMetrics, WorkerResolutionMetrics, WorkerShowtimesMetrics, WorkerSlotFanoutMetrics, WorkerSourceFilmsMetrics}
import services.tasks.CinemaContentCensus
import services.tasks.CinemaScrapeCensus
import services.tasks.ListingIncompleteMetrics
import services.tasks.ParkedScrapeMetrics
import services.tasks.RatingRunCensus
import services.tasks.WorkerTaskMetrics
import tools.{CacheOccupancy, ThreadPools}

/**
 * The process-wide worker metrics bundle: ONE Prometheus registry and ONE set of
 * metric objects, shared across every country's [[modules.wiring.WorkerWiring]] in the
 * single JVM.
 *
 * WHY ONE registry: the worker now runs a wiring per country in one process, but
 * Fly scrapes a single `/metrics` endpoint. A metric name may be registered only
 * once per registry, so the countries can't each own a registry with the same
 * `kinowo_worker_*` names — instead every worker metric is registered here once
 * with a leading `country` label, and each country's wiring writes only its own
 * `country="…"` slice. That way ALL countries' series surface on the one endpoint
 * (fixing the earlier "primary country's registry only, others headless" gap).
 *
 * JVM/process resource metrics (`process_*`, `jvm_*`) and the native-memory
 * sampler are genuinely process-level (one JVM for all countries), so they are
 * registered here ONCE and carry NO country label.
 *
 * Built once in [[modules.WorkerMain]] and injected into every wiring; a
 * single-country boot / test uses [[WorkerMetrics.singleCountry]].
 */
class WorkerMetrics(countryCodes: Seq[String], poolSize: settings.WorkerPoolSize, threadPools: tools.ThreadPools) {

  val registry: PrometheusRegistry = new PrometheusRegistry()

  // Process/JVM resource metrics (process CPU, RSS, GC, threads) — process-level,
  // registered once, no country label.
  JvmProcessMetrics.register(registry)

  // Failed Mongo writes and refused grants, process-level like the one client they go through
  // (tools.MongoWriteErrors); WorkerMain binds it as the process's sink.
  val mongoWriteErrors: tools.MongoWriteErrors.Series = tools.MongoWriteErrors.Series.worker(registry)

  // Native-memory + vitals sampler — one JVM, so a single process-level sampler.
  val jvmVitals: JvmVitalsSampler = new JvmVitalsSampler(registry, scheduler = threadPools.scheduler("worker-jvm-vitals"))

  // The intern pool every country's movie cache interns its slot strings into — one per
  // process, so a string Poland interned is the instance Germany gets back — and its
  // occupancy/eviction gauges, process-level for the same reason: a `country` label
  // would be a lie.
  val stringPool: models.StringPool = new models.StringPool
  StringPoolMetrics.register(registry, stringPool)

  // TTL indexes the reconciler could not bring into line — also process-level, and
  // also a count rather than a labelled series, for the reason its own doc gives.
  // The one mismatch set every country's reconcilers record into, which the gauge reads.
  val ttlIndexMismatches: tools.TtlIndexMismatches = new tools.TtlIndexMismatches
  TtlIndexMetrics.register(registry, ttlIndexMismatches)

  // In-process cache occupancy (`kinowo_worker_cache_*`), one labelled family for
  // every cache any country's wiring registers. Registered once here; the callback
  // reads whatever is in `cacheRegistrations` at scrape time, so a wiring built
  // later still surfaces without re-registering a metric name.
  private val cacheRegistrations =
    new java.util.concurrent.CopyOnWriteArrayList[WorkerCacheMetrics.Registration]()
  WorkerCacheMetrics.register(registry, () => {
    import scala.jdk.CollectionConverters.*
    cacheRegistrations.asScala.toSeq
  })

  /** Publish a cache's occupancy under `kinowo_worker_cache_*{country,cache}`.
   *  `read` is called on every scrape, so it must be cheap and must not throw. */
  def registerCache(country: String, cache: String, read: () => CacheOccupancy): Unit =
    val _ = cacheRegistrations.add(WorkerCacheMetrics.Registration(country, cache, read))

  // The registered-once task-pipeline metric objects, shared across countries.
  val taskSeries: WorkerTaskMetrics.Series = new WorkerTaskMetrics.Series(poolSize.value, countryCodes, registry)

  // Per-attempt outbound-HTTP outcome counter (kinowo_worker_http_total), one
  // registered-once family with a leading `country` label; each wiring binds its
  // own country's recorder into the innermost fetch decorator.
  val httpMetrics: WorkerHttpMetrics = new WorkerHttpMetrics(countryCodes, registry)

  // Per-attempt identity-resolution counter (kinowo_worker_resolution_total) —
  // what each per-source resolution cache saved or had to run. Same shape: one
  // registered-once family, each wiring binds its own country's recorders.
  val resolutionMetrics: WorkerResolutionMetrics = new WorkerResolutionMetrics(countryCodes, registry)

  // The share-card pipeline's series (kinowo_worker_share_cards_*) — see ShareCardMetrics.
  val shareCardSeries: services.sharecards.ShareCardMetrics.Series =
    new services.sharecards.ShareCardMetrics.Series(countryCodes, registry)

  // The sampled runtime-invariant audits (see services.tasks.RecheckedAudit): read-model content
  // against a fresh projection, and web_movies.shareCard against the card directory.
  val readModelContentAudit: services.tasks.RecheckedAudit.Series =
    new services.tasks.RecheckedAudit.Series(services.tasks.RecheckedAudit.Names.ReadModelContent, "read-model content", countryCodes, registry)
  val shareCardAudit: services.tasks.RecheckedAudit.Series =
    new services.tasks.RecheckedAudit.Series(services.tasks.RecheckedAudit.Names.ShareCards, "share-card pointer", countryCodes, registry)

  // The identity model's paced live lookup fill, per country — see IdentityLookupFillMetrics.
  val identityLookupFill: IdentityLookupFillMetrics = new IdentityLookupFillMetrics(countryCodes, registry)
  val identityModel: IdentityModelGauges = new IdentityModelGauges(countryCodes, registry)
  // Each country's identity projection — see IdentityProjectionGauges.
  val identityProjection: IdentityProjectionGauges = new IdentityProjectionGauges(countryCodes, registry)
  val identityAgreement: IdentityAgreementMetrics = new IdentityAgreementMetrics(countryCodes, registry)
  // Each country's takes by basis, and their changes — see IdentityTakeMetrics.
  val identityTakes: IdentityTakeMetrics = new IdentityTakeMetrics(countryCodes, registry)

  // Every periodic loop's pulse (kinowo_worker_scheduled_tick_*) — see ScheduledTickMetrics.
  val scheduledTicks: ScheduledTickMetrics = ScheduledTickMetrics.worker(registry)

  // WARN and ERROR lines the process logged (kinowo_worker_log_events_total), alerted on by WorkerErrorLogRate — see LogLevelMetrics.
  val logLevels: LogLevelMetrics = LogLevelMetrics.worker(registry).attach()

  // Listings landed incomplete, and venues stuck incomplete — see ListingIncompleteMetrics.
  val listingIncomplete: ListingIncompleteMetrics = new ListingIncompleteMetrics(countryCodes, registry)

  // Per-request outcome of the PAID egress legs (Zyte, Decodo) — see PaidEgressMetrics.
  val paidEgress: PaidEgressMetrics = new PaidEgressMetrics(countryCodes, registry)

  // The per-host circuit breakers' open hosts and openings, by leg — see HttpBreakerMetrics.
  val httpBreakers: HttpBreakerMetrics = new HttpBreakerMetrics(countryCodes, registry)

  // Venues parked by cause, and released by their cause's probe — see ParkedScrapeMetrics.
  val parkedScrapes: ParkedScrapeMetrics = new ParkedScrapeMetrics(countryCodes, registry)

  // Every in-app Telegram alert's delivery attempt — see TelegramNotificationMetrics.
  val telegramNotifications: TelegramNotificationMetrics = new TelegramNotificationMetrics(countryCodes, registry)

  // Census gauges, each registered once with a leading `country` label; a
  // per-country sampler (built in the wiring) writes its own slice.
  val corpusGauge:    Gauge          = WorkerCorpusMetrics.gauge(registry)
  val servedGauge:    Gauge          = WorkerSourceFilmsMetrics.gauge(registry)
  val showtimesGauge: Gauge          = WorkerShowtimesMetrics.gauge(registry)
  val widestSlotsGauge: Gauge        = WorkerSlotFanoutMetrics.gauge(registry)
  val cityOffSeasonGauge: Gauge      = WorkerCitySeasonMetrics.gauge(registry)
  val (ratingNotRunGauge, ratingOldestAgeGauge) = RatingRunCensus.gauges(registry)
  val (scrapeOldestAgeGauge, scrapeNeverScrapedGauge) = CinemaScrapeCensus.gauges(registry)
  val scrapeAgeQuantileGauge: Gauge = CinemaScrapeCensus.ageQuantileGauge(registry)
  val scrapeDueVenuesGauge: Gauge   = CinemaScrapeCensus.dueVenuesGauge(registry)
  val (contentOldestAgeGauge, neverContentGauge) = CinemaContentCensus.gauges(registry)
  val contentStaleVenuesGauge: Gauge = CinemaContentCensus.staleVenuesGauge(registry)
  val seasonalNotReopenedGauge: Gauge = CinemaContentCensus.notReopenedGauge(registry)
  val (retiredVenueRowsGauge, retiredVenueFutureGauge) = RetiredVenueCensus.gauges(registry)
  val copiedFeedPairsGauge: Gauge = services.cinemas.roster.CopiedFeedDetector.gauge(registry)

  // Counts census ticks that could not count the whole corpus. The gauges above publish
  // NOTHING on such a tick (a partial count is indistinguishable from a real collapse),
  // so this counter is what keeps a stuck census visible instead of frozen-and-plausible.
  val corpusCensusIncomplete: Counter = CorpusCensus.incompleteCounter(registry)

  // EVERY CENSUS SERIES EXISTS FROM BOOT, for every country this process serves: before its wiring builds the census
  // that writes it, and whether or not that census ever takes a reading. An absent series is then always a fault
  // (the family unwired, the process not exporting), never a quiet country, so an alert over one compares a value
  // instead of testing for a sample. Where the census's own constructor seeds a series, it is seeded here at the same
  // value; a reading nothing has taken yet that a 0 would misstate (an empty corpus, a roster with no stale venue) is
  // NaN, which every comparison reads as false and min/max_over_time skip. deploy.WorkerMetricsAtBootSpec holds every
  // family to this.
  for country <- countryCodes.flatMap(Country.byCode) do {
    val c = country.code
    WorkerCorpusMetrics.Subset.all.foreach(subset => corpusGauge.labelValues(c, subset).set(Double.NaN))
    country.cities.foreach { city =>
      WorkerSourceFilmsMetrics.Scope.all.foreach(scope => servedGauge.labelValues(c, city.slug.value, scope).set(0.0))
      showtimesGauge.labelValues(c, city.slug.value).set(0.0)
      cityOffSeasonGauge.labelValues(c, city.slug.value).set(0.0)
    }
    widestSlotsGauge.labelValues(c).set(0.0)
    services.tasks.RatingSources.forCountry(country).foreach { source =>
      ratingNotRunGauge.labelValues(c, source.kind.label).set(0.0)
      ratingOldestAgeGauge.labelValues(c, source.kind.label).set(0.0)
    }
    Seq(scrapeOldestAgeGauge, scrapeNeverScrapedGauge, contentOldestAgeGauge, neverContentGauge, retiredVenueFutureGauge)
      .foreach(_.labelValues(c).set(0.0))
    CinemaScrapeCensus.Quantiles.foreach(q => scrapeAgeQuantileGauge.labelValues(c, q.label).set(0.0))
    CinemaScrapeCensus.Modes.foreach(mode => scrapeDueVenuesGauge.labelValues(c, mode).set(0.0))
    Seq(contentStaleVenuesGauge, seasonalNotReopenedGauge, copiedFeedPairsGauge).foreach(_.labelValues(c).set(Double.NaN))
    RetiredVenueCensus.Collections.foreach(collection => retiredVenueRowsGauge.labelValues(c, collection).set(0.0))
    corpusCensusIncomplete.labelValues(c)
  }

  // Whether each env-gated alerter / integration is wired (see EnvGatedFeature): the
  // alerters are recorded per country by each wiring, the integrations once by WorkerMain.
  val envGatedFeatures: EnvGatedFeatureMetrics = new EnvGatedFeatureMetrics(registry)


  /** Start the process-level samplers (the per-country census samplers are started
   *  by each wiring). */
  def start(): Unit = jvmVitals.start()

  /** Stop the process-level samplers. */
  def stop(): Unit = jvmVitals.stop()
}

object WorkerMetrics {
  /** A single-country bundle — the default for a one-country boot and for the
   *  wiring/test constructs that don't inject a shared one. */
  def singleCountry(country: Country, poolSize: settings.WorkerPoolSize, threadPools: tools.ThreadPools): WorkerMetrics =
    new WorkerMetrics(Seq(country.code), poolSize, threadPools)
}
