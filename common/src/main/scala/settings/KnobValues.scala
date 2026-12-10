package settings

import scala.concurrent.duration.FiniteDuration

// The tuning knobs [[ProcessConfiguration]] resolves — one type each, for the same reason as
// `ConfigurationValues`: two Ints or two durations must not be swappable. Each is flippable
// on `/admin/config`; its default lives where it is read (`ProcessConfiguration`'s callers
// pass it), and it is unwrapped only where a scheduler, a semaphore or a query needs the
// number.

// ── Concurrency and budgets ──────────────────────────────────────────────────
/** `KINOWO_BG_CONCURRENCY` — run permits shared by scrape, enrichment and the refreshers. */
opaque type BackgroundConcurrency = Int
object BackgroundConcurrency { def apply(value: Int): BackgroundConcurrency = value; extension (x: BackgroundConcurrency) def value: Int = x; given CanEqual[BackgroundConcurrency, BackgroundConcurrency] = CanEqual.derived }
/** `KINOWO_WORKER_POOL_SIZE` — task-worker threads. */
opaque type WorkerPoolSize = Int
object WorkerPoolSize { def apply(value: Int): WorkerPoolSize = value; extension (x: WorkerPoolSize) def value: Int = x; given CanEqual[WorkerPoolSize, WorkerPoolSize] = CanEqual.derived }
/** `KINOWO_WORKER_LIVENESS_STALE_MINUTES` — how stale a heartbeat may get before /health fails. */
final case class LivenessStaleAfter(value: FiniteDuration) extends AnyVal
/** `KINOWO_CONFIG_REFRESH_SECONDS` — how often the admin overrides are re-read. */
final case class ConfigRefreshInterval(value: FiniteDuration) extends AnyVal

// ── Scrape cadence ────────────────────────────────────────────────────────────
/** `KINOWO_SCRAPE_CHUNK_SPREAD_MINUTES`. */
final case class ScrapeChunkSpread(value: FiniteDuration) extends AnyVal
/** `KINOWO_SCRAPE_INITIAL_DELAY_SECONDS`. */
final case class ScrapeInitialDelay(value: FiniteDuration) extends AnyVal
/** `KINOWO_SCRAPE_MAX_ENQUEUE_PER_TICK`. */
opaque type ScrapeMaxEnqueuePerTick = Int
object ScrapeMaxEnqueuePerTick { def apply(value: Int): ScrapeMaxEnqueuePerTick = value; extension (x: ScrapeMaxEnqueuePerTick) def value: Int = x; given CanEqual[ScrapeMaxEnqueuePerTick, ScrapeMaxEnqueuePerTick] = CanEqual.derived }
/** `KINOWO_SCRAPE_BOOT_RAMP_MINUTES`. */
final case class ScrapeBootRamp(value: FiniteDuration) extends AnyVal
/** `KINOWO_SCRAPE_ENQUEUE_SPREAD_SLICES`. */
opaque type ScrapeEnqueueSpreadSlices = Int
object ScrapeEnqueueSpreadSlices { def apply(value: Int): ScrapeEnqueueSpreadSlices = value; extension (x: ScrapeEnqueueSpreadSlices) def value: Int = x; given CanEqual[ScrapeEnqueueSpreadSlices, ScrapeEnqueueSpreadSlices] = CanEqual.derived }
/** `KINOWO_SCRAPE_MAX_OUTSTANDING_TASKS`. */
opaque type ScrapeMaxOutstandingTasks = Int
object ScrapeMaxOutstandingTasks { def apply(value: Int): ScrapeMaxOutstandingTasks = value; extension (x: ScrapeMaxOutstandingTasks) def value: Int = x; given CanEqual[ScrapeMaxOutstandingTasks, ScrapeMaxOutstandingTasks] = CanEqual.derived }
/** `KINOWO_SCRAPE_TASKS_PER_VENUE`. */
opaque type ScrapeTasksPerVenue = Int
object ScrapeTasksPerVenue { def apply(value: Int): ScrapeTasksPerVenue = value; extension (x: ScrapeTasksPerVenue) def value: Int = x; given CanEqual[ScrapeTasksPerVenue, ScrapeTasksPerVenue] = CanEqual.derived }
/** `KINOWO_SCRAPE_FRESHNESS_MINUTES` — how long a venue's scrape stays fresh. */
final case class ScrapeFreshness(value: FiniteDuration) extends AnyVal

// ── Enrichment and resolution ───────────────────────────────────────
/** `KINOWO_ENRICHMENT_MAX_ENQUEUE_PER_TICK`. */
opaque type EnrichmentMaxEnqueuePerTick = Int
object EnrichmentMaxEnqueuePerTick { def apply(value: Int): EnrichmentMaxEnqueuePerTick = value; extension (x: EnrichmentMaxEnqueuePerTick) def value: Int = x; given CanEqual[EnrichmentMaxEnqueuePerTick, EnrichmentMaxEnqueuePerTick] = CanEqual.derived }
/** `KINOWO_ENRICHMENT_TICK_INTERVAL_SECONDS`. */
final case class EnrichmentTickInterval(value: FiniteDuration) extends AnyVal
/** `KINOWO_DETAIL_MAX_ENQUEUE_PER_TICK`. */
opaque type DetailMaxEnqueuePerTick = Int
object DetailMaxEnqueuePerTick { def apply(value: Int): DetailMaxEnqueuePerTick = value; extension (x: DetailMaxEnqueuePerTick) def value: Int = x; given CanEqual[DetailMaxEnqueuePerTick, DetailMaxEnqueuePerTick] = CanEqual.derived }
/** `KINOWO_DETAIL_TICK_INTERVAL_SECONDS`. */
final case class DetailTickInterval(value: FiniteDuration) extends AnyVal
/** The settle reaper's period — the wiring passes the identity projection's interval. */
final case class SettleInterval(value: FiniteDuration) extends AnyVal
/** `KINOWO_OMDB_BACKFILL_INTERVAL_SECONDS`. */
final case class OmdbBackfillInterval(value: FiniteDuration) extends AnyVal
/** `KINOWO_FILMWEB_DROP_THRESHOLD` — consecutive drops before the Filmweb alert fires. */
opaque type FilmwebDropThreshold = Int
object FilmwebDropThreshold { def apply(value: Int): FilmwebDropThreshold = value; extension (x: FilmwebDropThreshold) def value: Int = x; given CanEqual[FilmwebDropThreshold, FilmwebDropThreshold] = CanEqual.derived }

// ── Caches and the read model ──────────────────────────────────────────────────
/** `KINOWO_CACHE_REHYDRATE_SECONDS` — the movie cache's backstop rehydrate. */
final case class CacheRehydrateInterval(value: FiniteDuration) extends AnyVal
/** `KINOWO_BOOT_HYDRATE_MAX_ATTEMPTS` — 0: retry the boot hydrate until it succeeds. */
opaque type BootHydrateMaxAttempts = Int
object BootHydrateMaxAttempts { def apply(value: Int): BootHydrateMaxAttempts = value; extension (x: BootHydrateMaxAttempts) def value: Int = x; given CanEqual[BootHydrateMaxAttempts, BootHydrateMaxAttempts] = CanEqual.derived }
/** `KINOWO_BOOT_HYDRATE_RETRY_MS`. */
final case class BootHydrateRetryInterval(value: FiniteDuration) extends AnyVal
/** `KINOWO_READMODEL_PRUNE_SECONDS`. */
final case class ReadModelPruneInterval(value: FiniteDuration) extends AnyVal
/** `KINOWO_READMODEL_PRUNE_BOOT_DELAY_SECONDS`. */
final case class ReadModelPruneBootDelay(value: FiniteDuration) extends AnyVal
/** `KINOWO_READMODEL_RELOAD_SECONDS` — the web read model's backstop reload. */
final case class ReadModelReloadInterval(value: FiniteDuration) extends AnyVal
/** `KINOWO_READMODEL_COLD_RETRY_SECONDS`. */
final case class ReadModelColdRetryInterval(value: FiniteDuration) extends AnyVal
/** How many rows one pass of a rechecked audit samples — either audit's own knob. */
sealed trait AuditSample extends Any { def value: Int }
/** `KINOWO_READMODEL_AUDIT_SAMPLE`. */
final case class ReadModelAuditSample(value: Int) extends AnyVal with AuditSample

// ── Share cards ─────────────────────────────────────────────────────────────────
/** `KINOWO_SHARE_CARD_BUDGET_MB` — the card store's disk budget, in bytes. */
opaque type ShareCardStorageBudget = Long
object ShareCardStorageBudget { def apply(bytes: Long): ShareCardStorageBudget = bytes; extension (x: ShareCardStorageBudget) def bytes: Long = x; given CanEqual[ShareCardStorageBudget, ShareCardStorageBudget] = CanEqual.derived }
/** `KINOWO_SHARE_CARD_MIN_FREE_MB` — the free space the card store leaves on its volume: below it, no new file is written. */
opaque type ShareCardMinimumFree = Long
object ShareCardMinimumFree { def apply(bytes: Long): ShareCardMinimumFree = bytes; extension (x: ShareCardMinimumFree) def bytes: Long = x; given CanEqual[ShareCardMinimumFree, ShareCardMinimumFree] = CanEqual.derived }
/** `KINOWO_SHARE_CARD_BACKFILL_MAX_BACKLOG`. */
opaque type ShareCardBackfillMaxBacklog = Int
object ShareCardBackfillMaxBacklog { def apply(value: Int): ShareCardBackfillMaxBacklog = value; extension (x: ShareCardBackfillMaxBacklog) def value: Int = x; given CanEqual[ShareCardBackfillMaxBacklog, ShareCardBackfillMaxBacklog] = CanEqual.derived }
/** `KINOWO_SHARE_CARD_DECODE_MEMORY_MB` — the vips child's memory cap. */
opaque type PosterDecodeMemoryCap = Long
object PosterDecodeMemoryCap { def apply(megabytes: Long): PosterDecodeMemoryCap = megabytes; extension (x: PosterDecodeMemoryCap) def megabytes: Long = x; given CanEqual[PosterDecodeMemoryCap, PosterDecodeMemoryCap] = CanEqual.derived }
/** `KINOWO_SHARE_CARD_FIRST_HOLD_SECONDS` — how long a new card waits for its share card. */
final case class ShareCardFirstHold(value: FiniteDuration) extends AnyVal
/** `KINOWO_SHARE_CARD_AUDIT_SAMPLE`. */
final case class ShareCardAuditSample(value: Int) extends AnyVal with AuditSample

// ── Mongo ─────────────────────────────────────────────────────────────────────
// (MongoProbeTimeout, MongoMaxPoolSize, MongoOptional live with the Mongo values.)

// ── Per-host pacing ─────────────────────────────────────────────────────────────
// (PaceKnob and HostPace live in the http module, beside the HostPolicies table that names them.)
