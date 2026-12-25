package settings

import java.nio.file.Path

import scala.concurrent.duration.FiniteDuration

// One type per configuration value [[ProcessConfiguration]] resolves (a test harness's own are in
// testkit's `HarnessValues`), so the compiler decides what may be passed where: a TMDB key cannot be handed to OMDb, a users database cannot open
// as the corpus, a settle interval cannot pace the enrichment reaper. Each is unwrapped
// (`.value`) only at the boundary that needs the raw value — the HTTP header, the driver call,
// the scheduler, the log line.

// ── Deployment ────────────────────────────────────────────────────────────────
/** `KINOWO_COUNTRIES` — the countries a worker process runs (codes resolved to countries). */
final case class WorkerCountries(value: Seq[models.Country]) extends AnyVal
/** A `KINOWO_COUNTRIES` code that names no country — reported, then skipped. */
opaque type UnknownCountryCode = String
object UnknownCountryCode { def apply(value: String): UnknownCountryCode = value; extension (x: UnknownCountryCode) def value: String = x; given CanEqual[UnknownCountryCode, UnknownCountryCode] = CanEqual.derived }
/** A setting an integration or alerter needs and does not have — its key, and why when it is
 *  set but unusable (`KEY (not a number)`). */
opaque type MissingSetting = String
object MissingSetting { def apply(value: String): MissingSetting = value; extension (x: MissingSetting) def value: String = x; given CanEqual[MissingSetting, MissingSetting] = CanEqual.derived }
/** `COMMIT_SHA` — the commit the running image was built from. */
opaque type CommitSha = String
object CommitSha { def apply(value: String): CommitSha = value; extension (x: CommitSha) def value: String = x; given CanEqual[CommitSha, CommitSha] = CanEqual.derived }
/** The run id `scripts/source-refresh` started a process for (`KINOWO_SOURCE_REFRESH_RUN`). */
opaque type SourceRefreshRun = String
object SourceRefreshRun { def apply(value: String): SourceRefreshRun = value; extension (x: SourceRefreshRun) def value: String = x; given CanEqual[SourceRefreshRun, SourceRefreshRun] = CanEqual.derived }
/** `GITHUB_SHA` — the commit a CI tool run is reporting on. */
opaque type GithubCommitSha = String
object GithubCommitSha { def apply(value: String): GithubCommitSha = value; extension (x: GithubCommitSha) def value: String = x; given CanEqual[GithubCommitSha, GithubCommitSha] = CanEqual.derived }
/** `PORT` — the port the worker's /health + /metrics server listens on. */
opaque type HealthPort = Int
object HealthPort { def apply(value: Int): HealthPort = value; extension (x: HealthPort) def value: Int = x; given CanEqual[HealthPort, HealthPort] = CanEqual.derived }
/** `PATH` — the directories an executable (vips) is looked for in, in order. */
final case class ExecutableSearchPath(value: Seq[Path]) extends AnyVal
/** `APP_MODE` — an explicit override of the mode Play derived for itself. */
enum ApplicationMode derives CanEqual { case Development, Test, Production }
/** Which kind of process a composition root is — the web tier, a worker, or a one-off tool's
 *  `main` — named where an outside system must tell them apart (mongod's `appName`). */
enum ProcessTier(val label: String) {
  case Web    extends ProcessTier("web")
  case Worker extends ProcessTier("worker")
  case Tool   extends ProcessTier("tool")
}

// ── Mongo ─────────────────────────────────────────────────────────────────────
/** `MONGODB_URI` — the cluster this process's corpus lives on. */
opaque type MongoUri = String
object MongoUri { def apply(value: String): MongoUri = value; extension (x: MongoUri) def value: String = x; given CanEqual[MongoUri, MongoUri] = CanEqual.derived }
// `MONGODB_DB` and `MONGODB_USERS_DB` are `DatabaseNames.scala`'s: `models.Country` names them.
/** `MONGODB_FLEET_DB` — the database every country's web and worker share for fleet-wide state (`services.FleetDatabase`). */
opaque type FleetDatabaseName = String
object FleetDatabaseName { def apply(value: String): FleetDatabaseName = value; extension (x: FleetDatabaseName) def value: String = x; given CanEqual[FleetDatabaseName, FleetDatabaseName] = CanEqual.derived }
/** `MONGODB_MOVIES_MIRROR_URI` — the local read-mirror /debug reads instead of the tunnel. */
opaque type MirrorMongoUri = String
object MirrorMongoUri {
  def apply(value: String): MirrorMongoUri = value
  extension (x: MirrorMongoUri) {
    def value: String = x
    /** The mirror is a Mongo cluster like any other, once chosen. */
    def asMongoUri: MongoUri = MongoUri(x)
  }
  given CanEqual[MirrorMongoUri, MirrorMongoUri] = CanEqual.derived
}
/** `REVIEW_LABELS_FILE` — the `identity-judgements.tsv` the /debug review pages write their answers into. */
final case class ReviewLabelsFile(value: Path) extends AnyVal
/** `MONGODB_PROBE_TIMEOUT_SECONDS` — how long a boot waits for Mongo to answer. */
final case class MongoProbeTimeout(value: FiniteDuration) extends AnyVal
/** How long a Mongo request waits for the driver to select a server before failing; unset, the driver's own 30 s,
 *  what the prod cluster wants to ride out a slow node. A loopback mirror's connection caps it short. */
final case class MongoServerSelectionTimeout(value: FiniteDuration) extends AnyVal
/** `KINOWO_MONGO_MAX_POOL_SIZE` — connections per MongoClient. */
opaque type MongoMaxPoolSize = Int
object MongoMaxPoolSize { def apply(value: Int): MongoMaxPoolSize = value; extension (x: MongoMaxPoolSize) def value: Int = x; given CanEqual[MongoMaxPoolSize, MongoMaxPoolSize] = CanEqual.derived }
/** The `appName` a MongoClient sends at its handshake, which mongod's slow-op log lines and
 *  `currentOp` show — derived from the process tier and its countries
 *  ([[ProcessConfiguration.mongoApplicationName]]). Build through [[MongoApplicationName.of]]. */
opaque type MongoApplicationName = String
object MongoApplicationName {
  extension (x: MongoApplicationName) def value: String = x
  given CanEqual[MongoApplicationName, MongoApplicationName] = CanEqual.derived

  /** The driver refuses (and so fails the boot over) an applicationName longer than this, in UTF-8 bytes. */
  val MaxBytes: Int = 128

  /** What a connection opened without a process's own name sends. */
  val Default: MongoApplicationName = of("kinowo")

  /** `raw`, cut to [[MaxBytes]] UTF-8 bytes at a character boundary. */
  def of(raw: String): MongoApplicationName = {
    val characters = raw.codePoints().toArray.toSeq.map(Character.toString)
    val widths     = characters.map(_.getBytes(java.nio.charset.StandardCharsets.UTF_8).length).scanLeft(0)(_ + _).drop(1)
    (characters.zip(widths).takeWhile(_._2 <= MaxBytes).map(_._1).mkString)
  }
}
/** `MONGODB_OPTIONAL` — a local dev's opt-out of the required-Mongo boot check. */
final case class MongoOptional(value: Boolean) extends AnyVal

// ── Third-party credentials and ids ─────────────────────────────────────────────
/** `TMDB_API_KEY` (a v3 key or a v4 read token). */
opaque type TmdbApiKey = String
object TmdbApiKey {
  def apply(value: String): TmdbApiKey = value
  given CanEqual[TmdbApiKey, TmdbApiKey] = CanEqual.derived
  extension (x: TmdbApiKey) {
    def value: String = x
    /** The header every TMDB request carries the key in — beside the `api_key` parameter, so a v3 key and a v4 read token
     *  both authenticate. Also how a convergence fill signs a TMDB request it was listed masked (`tools.FillCredentials`). */
    def authorization: Map[String, String] = Map("Authorization" -> s"Bearer $x")
  }
}
/** `OMDB_API_KEY`. */
opaque type OmdbApiKey = String
object OmdbApiKey { def apply(value: String): OmdbApiKey = value; extension (x: OmdbApiKey) def value: String = x; given CanEqual[OmdbApiKey, OmdbApiKey] = CanEqual.derived }
/** `WIKIDATA_USER_AGENT` — the User-Agent every Wikidata request carries. Wikimedia's policy refuses a request without a
 *  meaningful one (a client name and a way to reach its operator); the default names the client and its public site, so
 *  no personal contact lives in code. */
opaque type WikidataUserAgent = String
object WikidataUserAgent {
  def apply(value: String): WikidataUserAgent = value
  given CanEqual[WikidataUserAgent, WikidataUserAgent] = CanEqual.derived
  extension (x: WikidataUserAgent) {
    def value: String = x
    def header: Map[String, String] = Map("User-Agent" -> x)
  }
  val Default: WikidataUserAgent = WikidataUserAgent("kinowo/1.0 (+https://kinowo.net)")
}
/** `ZYTE_API_KEY`. */
opaque type ZyteApiKey = String
object ZyteApiKey { def apply(value: String): ZyteApiKey = value; extension (x: ZyteApiKey) def value: String = x; given CanEqual[ZyteApiKey, ZyteApiKey] = CanEqual.derived }
// (ProxyUser and ProxyPassword live in the http module, beside ProxyConfig.)
/** `FACEBOOK_APP_ID` — the Facebook app sign-in and the share-card re-scrape run as. */
opaque type FacebookAppId = String
object FacebookAppId { def apply(value: String): FacebookAppId = value; extension (x: FacebookAppId) def value: String = x; given CanEqual[FacebookAppId, FacebookAppId] = CanEqual.derived }
/** `FACEBOOK_APP_SECRET`. */
opaque type FacebookAppSecret = String
object FacebookAppSecret { def apply(value: String): FacebookAppSecret = value; extension (x: FacebookAppSecret) def value: String = x; given CanEqual[FacebookAppSecret, FacebookAppSecret] = CanEqual.derived }
/** A GitHub token allowed to start the retire-venues workflow (`actions: write` on the repository). */
opaque type GitHubDispatchToken = String
object GitHubDispatchToken { def apply(value: String): GitHubDispatchToken = value; extension (x: GitHubDispatchToken) def value: String = x; given CanEqual[GitHubDispatchToken, GitHubDispatchToken] = CanEqual.derived }
/** `FB_APP_ID` — the `fb:app_id` a page's Open Graph block carries. */
opaque type FacebookPageAppId = String
object FacebookPageAppId { def apply(value: String): FacebookPageAppId = value; extension (x: FacebookPageAppId) def value: String = x; given CanEqual[FacebookPageAppId, FacebookPageAppId] = CanEqual.derived }
/** `GA_MEASUREMENT_ID` — the GA4 property pages report to. */
opaque type GoogleAnalyticsMeasurementId = String
object GoogleAnalyticsMeasurementId { def apply(value: String): GoogleAnalyticsMeasurementId = value; extension (x: GoogleAnalyticsMeasurementId) def value: String = x; given CanEqual[GoogleAnalyticsMeasurementId, GoogleAnalyticsMeasurementId] = CanEqual.derived }
/** `SENTRY_LOADER_URL` — the Sentry loader script a page embeds. */
opaque type SentryLoaderUrl = String
object SentryLoaderUrl { def apply(value: String): SentryLoaderUrl = value; extension (x: SentryLoaderUrl) def value: String = x; given CanEqual[SentryLoaderUrl, SentryLoaderUrl] = CanEqual.derived }
/** `GOOGLE_CLIENT_ID`. */
opaque type GoogleClientId = String
object GoogleClientId { def apply(value: String): GoogleClientId = value; extension (x: GoogleClientId) def value: String = x; given CanEqual[GoogleClientId, GoogleClientId] = CanEqual.derived }
/** `GOOGLE_CLIENT_SECRET`. */
opaque type GoogleClientSecret = String
object GoogleClientSecret { def apply(value: String): GoogleClientSecret = value; extension (x: GoogleClientSecret) def value: String = x; given CanEqual[GoogleClientSecret, GoogleClientSecret] = CanEqual.derived }
/** `APPLE_BUNDLE_ID` — the iOS app Sign in with Apple tokens must be issued for. */
opaque type AppleBundleId = String
object AppleBundleId { def apply(value: String): AppleBundleId = value; extension (x: AppleBundleId) def value: String = x; given CanEqual[AppleBundleId, AppleBundleId] = CanEqual.derived }
/** `ADMIN_ALLOWLIST` — the emails allowed onto the operational pages. */
final case class AdminAllowlist(value: Set[String]) extends AnyVal
/** `TELEGRAM_BOT_TOKEN` — the bot every alerter posts as. */
opaque type TelegramBotToken = String
object TelegramBotToken { def apply(value: String): TelegramBotToken = value; extension (x: TelegramBotToken) def value: String = x; given CanEqual[TelegramBotToken, TelegramBotToken] = CanEqual.derived }
/** A Telegram chat an alerter posts to (`KINOWO_*_TG_CHAT_ID`). */
opaque type TelegramChatId = Long
object TelegramChatId { def apply(value: Long): TelegramChatId = value; extension (x: TelegramChatId) def value: Long = x; given CanEqual[TelegramChatId, TelegramChatId] = CanEqual.derived }
/** A forum topic within that chat (`KINOWO_*_TG_TOPIC_ID`). */
opaque type TelegramTopicId = Long
object TelegramTopicId { def apply(value: Long): TelegramTopicId = value; extension (x: TelegramTopicId) def value: Long = x; given CanEqual[TelegramTopicId, TelegramTopicId] = CanEqual.derived }

// ── Worker storage ─────────────────────────────────────────────────────────────
/** `KINOWO_SHARE_CARD_DIR` — where rendered share cards are kept; `{cc}` is the country. */
opaque type ShareCardDirectoryTemplate = String
object ShareCardDirectoryTemplate {
  def apply(value: String): ShareCardDirectoryTemplate = value
  given CanEqual[ShareCardDirectoryTemplate, ShareCardDirectoryTemplate] = CanEqual.derived
  extension (x: ShareCardDirectoryTemplate) {
    def value: String = x
    def forCountry(country: models.Country): Path = Path.of(x.replace("{cc}", country.code))
  }
}
/** `KINOWO_HEAP_DUMP_DIR` — where an on-demand or watchdog heap dump is written. */
final case class HeapDumpDirectory(value: Path) extends AnyVal
/** `KINOWO_SCRAPE_CITIES` — the city slugs a worker scrapes, overriding every modelled city. */
final case class ScrapeCitySlugs(value: Set[models.CitySlug]) extends AnyVal

// ── The identity model ──────────────────────────────────────────────────────────
/** `KINOWO_IDENTITY_RATING_GATE` — forces the identity phase-3 rating gate on (cards below the
 *  calibrated identity confidence served without ratings) for a country the worker wiring does not
 *  already gate (`ReadModelWiring.RatingGateCountries`: Germany, Spain). It cannot turn the gate off. */
final case class IdentityRatingGateEnabled(value: Boolean) extends AnyVal
/** `KINOWO_IDENTITY_RETENTION_DAYS` — how long a departed listing stays an identity input while a billed listing relates to
 *  it by title (`services.identity.ListingRetention`), counted from its departure against the model's clock
 *  (docs/design/identity-listing-retention.md). */
final case class IdentityRetentionWindow(value: FiniteDuration) extends AnyVal {
  def duration: java.time.Duration = java.time.Duration.ofMillis(value.toMillis)
}
/** `KINOWO_IDENTITY_SHADOW_INTERVAL_SECONDS` — how often the identity model's paced live lookup fill
 *  runs a round (its own claimed window, independent of the settle). */
final case class IdentityLookupFillInterval(value: FiniteDuration) extends AnyVal
/** `KINOWO_IDENTITY_SHADOW_INITIAL_DELAY_SECONDS` — how long after boot the fill's first round waits. */
final case class IdentityLookupFillInitialDelay(value: FiniteDuration) extends AnyVal
/** `KINOWO_IDENTITY_SHADOW_LOOKUP_RATE` — live asks per minute the lookup fill may make: the cap on
 *  its share of the lookup chain. */
opaque type IdentityLookupFillRate = Int
object IdentityLookupFillRate {
  def apply(perMinute: Int): IdentityLookupFillRate = perMinute
  given CanEqual[IdentityLookupFillRate, IdentityLookupFillRate] = CanEqual.derived
  extension (x: IdentityLookupFillRate) {
    def perMinute: Int = x
    def pace: FiniteDuration = scala.concurrent.duration.Duration(60000L / x.max(1), "millis")
    /** How many asks fit in `window` at this rate (at least one). */
    def allowanceOver(window: FiniteDuration): Int = (x.toLong * window.toSeconds / 60).toInt.max(1)
    def halved: IdentityLookupFillRate = IdentityLookupFillRate((x / 2).max(1))
  }
}
