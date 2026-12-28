package settings

import java.nio.file.Path
import java.util.Locale

import scala.concurrent.duration.*

import models.{CitySlug, Country}
import tools.Env
import tools.HostPace
import tools.PaceKnob
import tools.ProxyPassword
import tools.ProxyUser

/**
 * THE one resolver of this process's configuration. It is the only code that reads a
 * configuration key: every environment variable / system property the codebase consults is
 * an accessor here, and each comes out as a type of its own (see `ConfigurationValues`) —
 * never a bare String, Int or Duration — so the compiler, not a reviewer, keeps a TMDB key
 * out of an OMDb client and a settle interval out of the enrichment reaper.
 *
 * It reads through an [[Env]]: [[ProcessConfiguration.resolve]] binds that to the real
 * process (`Env.fromProcess` — env vars, then system properties), a spec
 * builds one over `Env.of(...)`. Accessors are `def`s that read the Env on every call, so an
 * `/admin/config` override (installed into the Env) reaches a value read per use without a
 * restart, and each numeric knob still self-registers on the admin page with its default.
 *
 * A `main` (AppLoader, WorkerMain, a tool's `main`) resolves ONE of these and hands it — or
 * the values it yields — down. `ProcessAccessLintSpec` keeps every other `src/main` file from
 * reading the process or an Env key; `ProcessConfigurationSpec` keeps every accessor typed.
 *
 * Facts about the PROCESS rather than tuning knobs (the commit, the port, PATH) are read with
 * `currentValue`, which does not list them on the admin page.
 *
 * What only a test, replay or measuring harness reads (the convergence legs' switches, the
 * identity tools' corpora and caches, the page tests' browser) is testkit's
 * `settings.HarnessConfiguration`, never here: a deployed process has no use for it.
 */
final class ProcessConfiguration(val env: Env) {

  private def text(key: String): Option[String] = env.get(key).map(_.trim).filter(_.nonEmpty)
  private def fact(key: String): Option[String] = env.currentValue(key).map(_.trim).filter(_.nonEmpty)

  // ── Deployment ──────────────────────────────────────────────────────────────
  /** `KINOWO_COUNTRY` — the country a single-country process (the web tier) serves. */
  def country: Country = text("KINOWO_COUNTRY").flatMap(Country.byCode).getOrElse(Country.default)

  /** `KINOWO_COUNTRIES` — the countries a worker runs: comma-separated codes, unknown ones
   *  skipped (named in `unknownCountryCodes`), the default country when none is usable. */
  def workerCountries: WorkerCountries = {
    val resolved = countryCodes.flatMap(Country.byCode).distinct
    WorkerCountries(if resolved.isEmpty then Seq(Country.default) else resolved)
  }

  /** The `KINOWO_COUNTRIES` codes that name no country — for the boot to warn about. */
  def unknownCountryCodes: Seq[UnknownCountryCode] = countryCodes.filter(Country.byCode(_).isEmpty).map(UnknownCountryCode(_))

  /** The `appName` this process's MongoClients send, so mongod's slow-op log and `currentOp`
   *  tell the tiers and countries apart: `kinowo-web-pl`, `kinowo-worker-de` (a multi-country
   *  worker joins its codes, `kinowo-worker-pl-uk`), `kinowo-tool-us`. */
  def mongoApplicationName(tier: ProcessTier): MongoApplicationName = {
    val countries = tier match {
      case ProcessTier.Worker => workerCountries.value
      case _                  => Seq(country)
    }
    MongoApplicationName.of(("kinowo" +: tier.label +: countries.map(_.code)).mkString("-"))
  }

  private def countryCodes: Seq[String] =
    text("KINOWO_COUNTRIES").toSeq.flatMap(_.split(",")).map(_.trim).filter(_.nonEmpty)

  /** `COMMIT_SHA`, or `unknown`. */
  def commit: CommitSha = CommitSha(fact("COMMIT_SHA").getOrElse("unknown"))
  /** The run id `scripts/source-refresh` started this process for (`scripts.EnqueueSourceRefresh` refuses any other). */
  def sourceRefreshRun: Option[SourceRefreshRun] = text("KINOWO_SOURCE_REFRESH_RUN").map(SourceRefreshRun(_))

  /** `GITHUB_SHA`, or `unknown`. */
  def githubCommit: GithubCommitSha = GithubCommitSha(fact("GITHUB_SHA").getOrElse("unknown"))

  /** `PORT`, else `default`. */
  def healthPort(default: HealthPort): HealthPort =
    fact("PORT").flatMap(_.toIntOption).map(HealthPort(_)).getOrElse(default)

  /** `APP_MODE`, when set to one of `dev|development`, `test`, `prod|production`. An
   *  unrecognised value is refused rather than guessed. */
  def applicationMode: Option[ApplicationMode] = fact("APP_MODE").map(_.toLowerCase(Locale.ROOT)).map {
    case "prod" | "production"  => ApplicationMode.Production
    case "test"                 => ApplicationMode.Test
    case "dev" | "development"  => ApplicationMode.Development
    case other                  => throw new IllegalArgumentException(s"Unknown APP_MODE: $other (expected dev|test|prod)")
  }

  /** `PATH`, split into its directories. */
  def executableSearchPath: ExecutableSearchPath =
    ExecutableSearchPath(fact("PATH").toSeq.flatMap(_.split(java.io.File.pathSeparator)).filter(_.nonEmpty).map(Path.of(_)))


  // ── Mongo ───────────────────────────────────────────────────────────────────
  /** `MONGODB_URI` / `MONGODB_DB`. */
  def mongoAddress: MongoAddress = MongoAddress(text("MONGODB_URI").map(MongoUri(_)), text("MONGODB_DB").map(MongoDatabaseName(_)))

  /** The process's own corpus connection — its [[mongoAddress]], its country's database, a tool's tuning — for a
   *  one-off script's `main`, which IS its own composition root; a wiring is handed its address and country instead. */
  def toolMongoConnection: MongoConnectionSettings =
    mongoAddress.connectionFor(country, MongoTuning.from(this, ProcessTier.Tool))

  /** `MONGODB_USERS_DB`. */
  def usersDatabase: Option[UsersDatabaseName] = text("MONGODB_USERS_DB").map(UsersDatabaseName(_))

  /** `MONGODB_FLEET_DB`. */
  def fleetDatabase: Option[FleetDatabaseName] = text("MONGODB_FLEET_DB").map(FleetDatabaseName(_))

  /** `MONGODB_MOVIES_MIRROR_URI`. */
  def mirrorMongoUri: Option[MirrorMongoUri] = text("MONGODB_MOVIES_MIRROR_URI").map(MirrorMongoUri(_))

  /** `REVIEW_LABELS_FILE`: the `identity-judgements.tsv` the dev review pages write their answers into -- the one a
   *  review worktree holds (`scripts/review-server`). Never searched for from the working directory: unset, the
   *  pages refuse to write rather than edit whatever checkout the server happened to start in. */
  def reviewLabelsFile: Option[ReviewLabelsFile] = text("REVIEW_LABELS_FILE").map(file => ReviewLabelsFile(Path.of(file)))

  // ── Third-party credentials and ids ─────────────────────────────────────────
  def tmdbApiKey: Option[TmdbApiKey]                         = text("TMDB_API_KEY").map(TmdbApiKey(_))
  def omdbApiKey: Option[OmdbApiKey]                         = text("OMDB_API_KEY").map(OmdbApiKey(_))
  /** `WIKIDATA_USER_AGENT`, else [[WikidataUserAgent.Default]]. */
  def wikidataUserAgent: WikidataUserAgent = text("WIKIDATA_USER_AGENT").map(WikidataUserAgent(_)).getOrElse(WikidataUserAgent.Default)
  def zyteApiKey: Option[ZyteApiKey]                         = text("ZYTE_API_KEY").map(ZyteApiKey(_))
  def proxyUser: Option[ProxyUser]                           = text("DECODO_PROXY_USER").map(ProxyUser(_))
  def proxyPassword: Option[ProxyPassword]                   = text("DECODO_PROXY_PASS").map(ProxyPassword(_))
  def facebookAppId: Option[FacebookAppId]                   = text("FACEBOOK_APP_ID").map(FacebookAppId(_))
  def facebookAppSecret: Option[FacebookAppSecret]           = text("FACEBOOK_APP_SECRET").map(FacebookAppSecret(_))
  def githubDispatchToken: Option[GitHubDispatchToken]       = text("KINOWO_GITHUB_DISPATCH_TOKEN").map(GitHubDispatchToken(_))
  def facebookPageAppId: Option[FacebookPageAppId]           = text("FB_APP_ID").map(FacebookPageAppId(_))
  def googleAnalyticsId: Option[GoogleAnalyticsMeasurementId] = text("GA_MEASUREMENT_ID").map(GoogleAnalyticsMeasurementId(_))
  def sentryLoaderUrl: Option[SentryLoaderUrl]               = text("SENTRY_LOADER_URL").map(SentryLoaderUrl(_))
  def googleClientId: Option[GoogleClientId]                 = text("GOOGLE_CLIENT_ID").map(GoogleClientId(_))
  def googleClientSecret: Option[GoogleClientSecret]         = text("GOOGLE_CLIENT_SECRET").map(GoogleClientSecret(_))

  /** `APPLE_BUNDLE_ID`, else the app's own bundle id. */
  def appleBundleId: AppleBundleId = AppleBundleId(text("APPLE_BUNDLE_ID").getOrElse("dev.kinowo.Kinowo"))

  /** `ADMIN_ALLOWLIST` — comma-separated emails; empty (nobody) when unset. */
  def adminAllowlist: AdminAllowlist =
    AdminAllowlist(text("ADMIN_ALLOWLIST").toSeq.flatMap(_.split(",")).map(_.trim).filter(_.nonEmpty).toSet)

  // ── Alert routes ────────────────────────────────────────────────────────────
  /** Where an alerter posts, or the settings whose absence leaves it unrouted. */
  def telegramRoute(route: AlertRoute): Either[Seq[MissingSetting], TelegramRoute] = {
    val token = text(AlertRoute.TokenKey).map(TelegramBotToken(_))
    val chat: Either[String, TelegramChatId] = text(route.chatKey) match {
      case None      => Left(route.chatKey)
      case Some(raw) => raw.toLongOption.map(TelegramChatId(_)).toRight(s"${route.chatKey} (not a number)")
    }
    (token, chat) match {
      case (Some(bot), Right(chatId)) => Right(TelegramRoute(bot, chatId, text(route.topicKey).flatMap(_.toLongOption).map(TelegramTopicId(_))))
      case _                          => Left((token.fold(Seq(AlertRoute.TokenKey))(_ => Nil) ++ chat.left.toSeq).map(MissingSetting(_)))
    }
  }

  /** The keys `feature` needs that this configuration lacks — empty when it is on. */
  def missingFor(feature: GatedIntegration): Seq[MissingSetting] = feature.keys.filter(text(_).isEmpty).map(MissingSetting(_))

  // ── Worker storage ──────────────────────────────────────────────────────────
  /** `KINOWO_SHARE_CARD_DIR`, else `/share-cards`. */
  def shareCardDirectory: ShareCardDirectoryTemplate =
    ShareCardDirectoryTemplate(text("KINOWO_SHARE_CARD_DIR").getOrElse("/share-cards"))

  /** `KINOWO_HEAP_DUMP_DIR`, else `/data/heapdumps`. */
  def heapDumpDirectory: HeapDumpDirectory = HeapDumpDirectory(Path.of(text("KINOWO_HEAP_DUMP_DIR").getOrElse("/data/heapdumps")))

  /** `KINOWO_SCRAPE_CITIES` — lowercased slugs; None when unset or naming nothing. */
  def scrapeCitySlugs: Option[ScrapeCitySlugs] =
    text("KINOWO_SCRAPE_CITIES").map(_.split(",").iterator.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).map(CitySlug(_)).toSet)
      .filter(_.nonEmpty).map(ScrapeCitySlugs(_))

  // ── Tuning knobs ────────────────────────────────────────────────────────────
  // Each takes its compiled-in default from the caller, and — like every numeric knob — falls
  // back to it for an unset, unparseable or non-positive value rather than crash or disable
  // the work. The default is what the admin page lists.
  private def count(key: String, default: Int): Int = env.positiveInt(key, default)
  private def seconds(key: String, default: FiniteDuration): FiniteDuration = env.positiveLong(key, default.toSeconds).seconds
  private def minutes(key: String, default: FiniteDuration): FiniteDuration = env.positiveLong(key, default.toMinutes).minutes
  private def millis(key: String, default: FiniteDuration): FiniteDuration = env.positiveLong(key, default.toMillis).millis

  def mongoProbeTimeout(default: MongoProbeTimeout): MongoProbeTimeout =
    MongoProbeTimeout(seconds("MONGODB_PROBE_TIMEOUT_SECONDS", default.value))
  def mongoMaxPoolSize(default: MongoMaxPoolSize): MongoMaxPoolSize = MongoMaxPoolSize(count("KINOWO_MONGO_MAX_POOL_SIZE", default.value))
  def mongoOptional: MongoOptional = MongoOptional(env.flag("MONGODB_OPTIONAL"))


  def backgroundConcurrency(default: BackgroundConcurrency): BackgroundConcurrency =
    BackgroundConcurrency(count("KINOWO_BG_CONCURRENCY", default.value))
  def workerPoolSize(default: WorkerPoolSize): WorkerPoolSize = WorkerPoolSize(count("KINOWO_WORKER_POOL_SIZE", default.value))
  def livenessStaleAfter(default: LivenessStaleAfter): LivenessStaleAfter =
    LivenessStaleAfter(minutes("KINOWO_WORKER_LIVENESS_STALE_MINUTES", default.value))
  def configRefreshInterval(default: ConfigRefreshInterval): ConfigRefreshInterval =
    ConfigRefreshInterval(seconds("KINOWO_CONFIG_REFRESH_SECONDS", default.value))

  def scrapeChunkSpread(default: ScrapeChunkSpread): ScrapeChunkSpread =
    ScrapeChunkSpread(minutes("KINOWO_SCRAPE_CHUNK_SPREAD_MINUTES", default.value))
  def scrapeInitialDelay(default: ScrapeInitialDelay): ScrapeInitialDelay =
    ScrapeInitialDelay(seconds("KINOWO_SCRAPE_INITIAL_DELAY_SECONDS", default.value))
  def scrapeMaxEnqueuePerTick(default: ScrapeMaxEnqueuePerTick): ScrapeMaxEnqueuePerTick =
    ScrapeMaxEnqueuePerTick(count("KINOWO_SCRAPE_MAX_ENQUEUE_PER_TICK", default.value))
  def scrapeBootRamp(default: ScrapeBootRamp): ScrapeBootRamp = ScrapeBootRamp(minutes("KINOWO_SCRAPE_BOOT_RAMP_MINUTES", default.value))
  def scrapeEnqueueSpreadSlices(default: ScrapeEnqueueSpreadSlices): ScrapeEnqueueSpreadSlices =
    ScrapeEnqueueSpreadSlices(count("KINOWO_SCRAPE_ENQUEUE_SPREAD_SLICES", default.value))
  def scrapeMaxOutstandingTasks(default: ScrapeMaxOutstandingTasks): ScrapeMaxOutstandingTasks =
    ScrapeMaxOutstandingTasks(count("KINOWO_SCRAPE_MAX_OUTSTANDING_TASKS", default.value))
  def scrapeTasksPerVenue(default: ScrapeTasksPerVenue): ScrapeTasksPerVenue =
    ScrapeTasksPerVenue(count("KINOWO_SCRAPE_TASKS_PER_VENUE", default.value))
  def scrapeFreshness(default: ScrapeFreshness): ScrapeFreshness = ScrapeFreshness(minutes("KINOWO_SCRAPE_FRESHNESS_MINUTES", default.value))

  def enrichmentMaxEnqueuePerTick(default: EnrichmentMaxEnqueuePerTick): EnrichmentMaxEnqueuePerTick =
    EnrichmentMaxEnqueuePerTick(count("KINOWO_ENRICHMENT_MAX_ENQUEUE_PER_TICK", default.value))
  def enrichmentTickInterval(default: EnrichmentTickInterval): EnrichmentTickInterval =
    EnrichmentTickInterval(seconds("KINOWO_ENRICHMENT_TICK_INTERVAL_SECONDS", default.value))
  def detailMaxEnqueuePerTick(default: DetailMaxEnqueuePerTick): DetailMaxEnqueuePerTick =
    DetailMaxEnqueuePerTick(count("KINOWO_DETAIL_MAX_ENQUEUE_PER_TICK", default.value))
  def detailTickInterval(default: DetailTickInterval): DetailTickInterval =
    DetailTickInterval(seconds("KINOWO_DETAIL_TICK_INTERVAL_SECONDS", default.value))
  def omdbBackfillInterval(default: OmdbBackfillInterval): OmdbBackfillInterval =
    OmdbBackfillInterval(seconds("KINOWO_OMDB_BACKFILL_INTERVAL_SECONDS", default.value))
  def filmwebDropThreshold(default: FilmwebDropThreshold): FilmwebDropThreshold =
    FilmwebDropThreshold(count("KINOWO_FILMWEB_DROP_THRESHOLD", default.value))

  def cacheRehydrateInterval(default: CacheRehydrateInterval): CacheRehydrateInterval =
    CacheRehydrateInterval(seconds("KINOWO_CACHE_REHYDRATE_SECONDS", default.value))
  /** `KINOWO_BOOT_HYDRATE_MAX_ATTEMPTS` — how many times the boot hydrate retries an empty read;
   *  0 (the default, and what a non-positive value means) hydrates once and does not retry. */
  def bootHydrateMaxAttempts: BootHydrateMaxAttempts =
    BootHydrateMaxAttempts(count("KINOWO_BOOT_HYDRATE_MAX_ATTEMPTS", 0))
  def bootHydrateRetryInterval(default: BootHydrateRetryInterval): BootHydrateRetryInterval =
    BootHydrateRetryInterval(millis("KINOWO_BOOT_HYDRATE_RETRY_MS", default.value))
  def readModelPruneInterval(default: ReadModelPruneInterval): ReadModelPruneInterval =
    ReadModelPruneInterval(seconds("KINOWO_READMODEL_PRUNE_SECONDS", default.value))
  def readModelPruneBootDelay(default: ReadModelPruneBootDelay): ReadModelPruneBootDelay =
    ReadModelPruneBootDelay(seconds("KINOWO_READMODEL_PRUNE_BOOT_DELAY_SECONDS", default.value))
  def readModelReloadInterval(default: ReadModelReloadInterval): ReadModelReloadInterval =
    ReadModelReloadInterval(seconds("KINOWO_READMODEL_RELOAD_SECONDS", default.value))
  def readModelColdRetryInterval(default: ReadModelColdRetryInterval): ReadModelColdRetryInterval =
    ReadModelColdRetryInterval(seconds("KINOWO_READMODEL_COLD_RETRY_SECONDS", default.value))
  /** `KINOWO_IDENTITY_RATING_GATE` (`1` or `true`) — confidence-gated ratings, forced on for a country
   *  that is not in `ReadModelWiring.RatingGateCountries` (those are gated whatever it says). */
  def identityRatingGate: IdentityRatingGateEnabled = IdentityRatingGateEnabled(env.flag("KINOWO_IDENTITY_RATING_GATE"))
  // The lookup fill's three settings keep their `KINOWO_IDENTITY_SHADOW_*` env names from when
  // the fill rode the retired shadow run: the deploy manifests (movies-gitops'
  // `worker/overlays/<cc>/patch.yaml` sets `KINOWO_IDENTITY_SHADOW_LOOKUP_RATE` for every
  // country), the Grafana panel and docs/design/identity-resolver.md §19 all name them so.
  // Renaming one means renaming it there in the same rollout, or the worker silently falls
  // back to the compiled-in default.
  def identityRetentionWindow(default: IdentityRetentionWindow): IdentityRetentionWindow =
    IdentityRetentionWindow(env.positiveLong("KINOWO_IDENTITY_RETENTION_DAYS", default.value.toDays).days)
  def identityLookupFillInterval(default: IdentityLookupFillInterval): IdentityLookupFillInterval =
    IdentityLookupFillInterval(seconds("KINOWO_IDENTITY_SHADOW_INTERVAL_SECONDS", default.value))
  def identityLookupFillInitialDelay(default: IdentityLookupFillInitialDelay): IdentityLookupFillInitialDelay =
    IdentityLookupFillInitialDelay(seconds("KINOWO_IDENTITY_SHADOW_INITIAL_DELAY_SECONDS", default.value))
  def identityLookupFillRate(default: IdentityLookupFillRate): IdentityLookupFillRate =
    IdentityLookupFillRate(count("KINOWO_IDENTITY_SHADOW_LOOKUP_RATE", default.perMinute))
  def readModelAuditSample(default: ReadModelAuditSample): ReadModelAuditSample =
    ReadModelAuditSample(count("KINOWO_READMODEL_AUDIT_SAMPLE", default.value))

  def shareCardStorageBudget(default: ShareCardStorageBudget): ShareCardStorageBudget =
    ShareCardStorageBudget(env.positiveLong("KINOWO_SHARE_CARD_BUDGET_MB", default.bytes / (1024 * 1024)) * 1024 * 1024)
  def shareCardMinimumFree(default: ShareCardMinimumFree): ShareCardMinimumFree =
    ShareCardMinimumFree(env.positiveLong("KINOWO_SHARE_CARD_MIN_FREE_MB", default.bytes / (1024 * 1024)) * 1024 * 1024)
  def shareCardBackfillMaxBacklog(default: ShareCardBackfillMaxBacklog): ShareCardBackfillMaxBacklog =
    ShareCardBackfillMaxBacklog(count("KINOWO_SHARE_CARD_BACKFILL_MAX_BACKLOG", default.value))
  def posterDecodeMemoryCap(default: PosterDecodeMemoryCap): PosterDecodeMemoryCap =
    PosterDecodeMemoryCap(env.positiveLong("KINOWO_SHARE_CARD_DECODE_MEMORY_MB", default.megabytes))
  def shareCardFirstHold(default: ShareCardFirstHold): ShareCardFirstHold =
    ShareCardFirstHold(seconds("KINOWO_SHARE_CARD_FIRST_HOLD_SECONDS", default.value))
  def shareCardAuditSample(default: ShareCardAuditSample): ShareCardAuditSample =
    ShareCardAuditSample(count("KINOWO_SHARE_CARD_AUDIT_SAMPLE", default.value))

  /** `knob`'s live pace, else `default` — read per request so an admin flip takes effect at
   *  once. A non-positive or unparseable value keeps the default rather than unpacing a host. */
  def hostPace(knob: PaceKnob, default: HostPace): HostPace =
    HostPace(java.time.Duration.ofMillis(env.positiveLong(knob.key, default.value.toMillis)))
}

object ProcessConfiguration {

  /** This process's configuration: environment variables → system properties. Call once,
   *  from a `main`. */
  def resolve(): ProcessConfiguration = new ProcessConfiguration(Env.fromProcess())
}

/** Where an alerter's Telegram route is configured: its chat and optional topic. */
enum AlertRoute(val chatKey: String, val topicKey: String) {
  case FilmwebFallback extends AlertRoute("KINOWO_FALLBACK_TG_CHAT_ID", "KINOWO_FALLBACK_TG_TOPIC_ID")
  case FilmwebDrop     extends AlertRoute("KINOWO_FILMWEB_DROP_TG_CHAT_ID", "KINOWO_FILMWEB_DROP_TG_TOPIC_ID")
}

object AlertRoute {
  val TokenKey = "TELEGRAM_BOT_TOKEN"
}

/** A resolved alert route. */
final case class TelegramRoute(token: TelegramBotToken, chatId: TelegramChatId, topicId: Option[TelegramTopicId])

/** An external integration a missing secret switches off without failing the boot — see
 *  `WorkerIntegrations`. `keys` are the settings it needs, all of them. */
enum GatedIntegration(val featureName: String, val keys: Seq[String]) {
  case Tmdb             extends GatedIntegration("tmdb", Seq("TMDB_API_KEY"))
  case Omdb             extends GatedIntegration("omdb", Seq("OMDB_API_KEY"))
  case ResidentialProxy extends GatedIntegration("residential_proxy", Seq("DECODO_PROXY_USER", "DECODO_PROXY_PASS"))
  case Zyte             extends GatedIntegration("zyte", Seq("ZYTE_API_KEY"))
  case Sentry           extends GatedIntegration("sentry", Seq("SENTRY_DSN"))
  case FacebookRescrape extends GatedIntegration("facebook_rescrape", Seq("FACEBOOK_APP_ID", "FACEBOOK_APP_SECRET"))
}
