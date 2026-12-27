package settings

import java.nio.file.Path

// One type per configuration value [[HarnessConfiguration]] resolves, as `ConfigurationValues` is
// for [[ProcessConfiguration]]: unwrapped (`.value`) only at the boundary that needs the raw value.

/** `KINOWO_FIXTURE_DIR` — the fixture tree the recorder (`RecordAllDataToFixture`) writes into. */
opaque type RecordingFixtureDirectory = String
object RecordingFixtureDirectory { def apply(value: String): RecordingFixtureDirectory = value; extension (x: RecordingFixtureDirectory) def value: String = x; given CanEqual[RecordingFixtureDirectory, RecordingFixtureDirectory] = CanEqual.derived }
/** `KINOWO_ALLOW_REMOTE_IT` — an integration run deliberately allowed onto a credentialed
 *  cluster. */
final case class RemoteIntegrationAllowed(value: Boolean) extends AnyVal
/** Each test JVM of the run takes a database prefix of its own (a mutation shard's several runner JVMs share one server). */
final case class DatabasePerJvm(value: Boolean) extends AnyVal
/** `KINOWO_RACE_SEED` — the seed round 1 of a concurrency spec is drawn from. */
opaque type RaceSeed = Long
object RaceSeed { def apply(value: Long): RaceSeed = value; extension (x: RaceSeed) def value: Long = x; given CanEqual[RaceSeed, RaceSeed] = CanEqual.derived }
/** `PROPERTY_SEED` — the base seed a property spec draws its cases from (`services.SeededProperties`). */
opaque type PropertySeed = Long
object PropertySeed { def apply(value: Long): PropertySeed = value; extension (x: PropertySeed) def value: Long = x; given CanEqual[PropertySeed, PropertySeed] = CanEqual.derived }
/** `KINOWO_CONVERGENCE_ENRICHMENT_FIXTURES` — the fixture tree a convergence replay uses. */
opaque type EnrichmentFixtureTree = String
object EnrichmentFixtureTree { def apply(value: String): EnrichmentFixtureTree = value; extension (x: EnrichmentFixtureTree) def value: String = x; given CanEqual[EnrichmentFixtureTree, EnrichmentFixtureTree] = CanEqual.derived }
/** `KINOWO_CONVERGENCE_HERMETIC` — a convergence leg refuses every request it cannot replay. */
final case class HermeticReplay(value: Boolean) extends AnyVal
/** `KINOWO_CONVERGENCE_FILL_ONLY` — a convergence leg replays its tree as a hermetic one does (no
 *  expiry, remembered failures replayed) but fetches, live, only what the tree lacks, and records it:
 *  the `Identity model convergence` build's overlay of the model's own enrichment. */
final case class GapFill(value: Boolean) extends AnyVal
/** `KINOWO_CONVERGENCE_ORDER_PASSES` — the order-independence passes (`0,1`) a split order row replays
 *  and compares; every pass when unset. A leg over its time budget splits its passes across rows. */
final case class OrderPasses(indices: Seq[Int]) extends AnyVal
/** `KINOWO_CONVERGENCE_ORDER_PASS_OUT` — where a ONE-PASS order row writes its pass's corpus (`pass<N>.bin.gz`) for the
 *  comparison job, which compares the passes rather than this row. */
final case class OrderPassOut(value: Path) extends AnyVal
/** `KINOWO_CONVERGENCE_ORDER_PASS_IN` — the order passes' corpora a COMPARISON job reads (`pass<N>.bin.gz`, as the
 *  one-pass rows wrote them) and compares, in place of replaying them. */
final case class OrderPassIn(value: Path) extends AnyVal
/** `KINOWO_IDENTITY_LOOKUPS` — the convergence leg sweeps identity lookups. */
final case class IdentityLookupSweepEnabled(value: Boolean) extends AnyVal
/** `KINOWO_CONVERGENCE_CORPUS_RUN` — the CI run that recorded the replayed corpus. */
opaque type CorpusRunId = String
object CorpusRunId { def apply(value: String): CorpusRunId = value; extension (x: CorpusRunId) def value: String = x; given CanEqual[CorpusRunId, CorpusRunId] = CanEqual.derived }
/** `KINOWO_CONVERGENCE_CORPUS_RECORDED_AT`. */
opaque type CorpusRecordedAt = String
object CorpusRecordedAt { def apply(value: String): CorpusRecordedAt = value; extension (x: CorpusRecordedAt) def value: String = x; given CanEqual[CorpusRecordedAt, CorpusRecordedAt] = CanEqual.derived }
/** `KINOWO_CONVERGENCE_GREEN_CORPUS_RUN` — the run that recorded the last green corpus. */
opaque type GreenCorpusRunId = String
object GreenCorpusRunId { def apply(value: String): GreenCorpusRunId = value; extension (x: GreenCorpusRunId) def value: String = x; given CanEqual[GreenCorpusRunId, GreenCorpusRunId] = CanEqual.derived }
/** `KINOWO_CONVERGENCE_GREEN_CORPUS_RECORDED_AT`. */
opaque type GreenCorpusRecordedAt = String
object GreenCorpusRecordedAt { def apply(value: String): GreenCorpusRecordedAt = value; extension (x: GreenCorpusRecordedAt) def value: String = x; given CanEqual[GreenCorpusRecordedAt, GreenCorpusRecordedAt] = CanEqual.derived }
/** `KINOWO_CONVERGENCE_GREEN_CORPUS_DIR` — where that green corpus was restored to. */
final case class GreenCorpusDirectory(value: Path) extends AnyVal
/** `KINOWO_CONVERGENCE_SCRAPES_URI` — a production dump of real scrapes, read-only. */
opaque type ConvergenceScrapesUri = String
object ConvergenceScrapesUri { def apply(value: String): ConvergenceScrapesUri = value; extension (x: ConvergenceScrapesUri) def value: String = x; given CanEqual[ConvergenceScrapesUri, ConvergenceScrapesUri] = CanEqual.derived }
/** `KINOWO_CONVERGENCE_SCRAPES_DB` — that dump's database. */
opaque type ConvergenceScrapesDatabaseName = String
object ConvergenceScrapesDatabaseName { def apply(value: String): ConvergenceScrapesDatabaseName = value; extension (x: ConvergenceScrapesDatabaseName) def value: String = x; given CanEqual[ConvergenceScrapesDatabaseName, ConvergenceScrapesDatabaseName] = CanEqual.derived }
/** `GITHUB_STEP_SUMMARY` — the file a CI step's markdown summary is appended to. */
final case class StepSummaryFile(value: Path) extends AnyVal
/** `KINOWO_HARD_CLUSTERS_COUNTRIES` — the countries a hard-cluster run is narrowed to. */
final case class HardClusterCountries(value: Set[models.Country]) extends AnyVal
/** `KINOWO_HARD_CLUSTERS_DUMP` (`1` or `true`) — print every hard-cluster pass's films. */
final case class HardClusterDump(value: Boolean) extends AnyVal
/** `KINOWO_IDENTITY_CORPUS_DIR` — recorded corpora the listing-key spec sweeps. */
final case class IdentityCorpusDirectory(value: Path) extends AnyVal
/** `KINOWO_IDENTITY_CACHE` (default `~/.cache/kinowo-identity`) — the identity tools' cache: the recordings they fetched. */
final case class IdentityCache(value: Path) extends AnyVal
final case class NewestCachedRecording(value: Boolean) extends AnyVal
/** `KINOWO_E2E_FETCH_PINNED` (on by default) — the e2e corpus specs fetch the pinned recording's corpus for a country no named or restored corpus holds. */
final case class FetchPinnedCorpus(value: Boolean) extends AnyVal
/** `KINOWO_IDENTITY_GATE=strict` — the identity query-coverage gate fails on any gap. */
final case class IdentityGateStrict(value: Boolean) extends AnyVal
/** How many times longer than its default every test wait bound runs (`tools.SpecTimeouts`). */
opaque type SpecTimeScale = Int
object SpecTimeScale { def apply(value: Int): SpecTimeScale = value; extension (x: SpecTimeScale) def value: Int = x; given CanEqual[SpecTimeScale, SpecTimeScale] = CanEqual.derived }
/** `KINOWO_IDENTITY_FULL` — the full recorded corpora the identity gate measures. */
final case class IdentityFullCorpora(value: Set[models.Country]) extends AnyVal
/** `KINOWO_IDENTITY_OUT` — where the identity shadow run writes its reports and calibration dataset. */
final case class IdentityShadowOutput(value: Path) extends AnyVal
/** `KINOWO_IDENTITY_SEED_FILMS` — today's films as listing-key sets, the ID-seeding review's previous assignment. */
final case class IdentitySeedFilms(value: Path) extends AnyVal
/** `KINOWO_IDENTITY_AGREEMENT_CACHE` — the signal-combination experiment's answer cache the resolver-only replay reads
 *  other film database families from before asking them live. */
final case class IdentityAgreementCache(value: Path) extends AnyVal
/** `KINOWO_IDENTITY_FAMILY_SEED` — prod's `identity_family_answers`, exported per country database, for the capture to file first. */
final case class IdentityFamilySeed(value: Path) extends AnyVal
/** `KINOWO_IDENTITY_POSTER_CACHE` — posters already downloaded (`img/<sha1 of the URL>`, an `.err` beside a failed one) and
 *  TMDB films' poster lists (`tmdb/<id>.json`), which the unmatched-cluster capture hashes before fetching anything. */
final case class IdentityPosterCache(value: Path) extends AnyVal
/** `KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY` — a resolver-only replay asks TMDB and IMDb live for what its recording cannot answer. */
opaque type IdentityLiveGaps = String
object IdentityLiveGaps { def apply(tmdbKey: String): IdentityLiveGaps = tmdbKey; extension (x: IdentityLiveGaps) def tmdbKey: String = x; given CanEqual[IdentityLiveGaps, IdentityLiveGaps] = CanEqual.derived }
/** `KINOWO_IDENTITY_LIVE_PER_HOST` — how many live reads a capture runs at once per host (default 4); `scripts/identity-capture.sh`
 *  splits one budget between the countries it runs side by side, and each run halves its own on a 429 or 503. */
opaque type IdentityLivePerHost = Int
object IdentityLivePerHost { def apply(value: Int): IdentityLivePerHost = value; extension (x: IdentityLivePerHost) def value: Int = x; given CanEqual[IdentityLivePerHost, IdentityLivePerHost] = CanEqual.derived }
/** `KINOWO_IDENTITY_FOCUS` — title phrases a measurement run shows old against new, and stops. A
 *  title is in focus when it holds EVERY word of one phrase, so "dark city" is Dark City, not every
 *  dark or city title. The whole corpus is resolved and only the focus shown, so a focused answer is
 *  the measurement's; `alone` (`KINOWO_IDENTITY_FOCUS_ALONE`) resolves the focused listings by
 *  themselves instead — seconds, but a family member outside the focus can change the answer. */
final case class IdentityFocus(phrases: Seq[Set[String]], alone: Boolean = false) {
  def covers(titleWords: Set[String]): Boolean = phrases.exists(_.subsetOf(titleWords))
}
/** `KINOWO_IDENTITY_RECORD_CHECK` — the country whose recording pass the identity gate checks. */
final case class IdentityRecordCheck(value: models.Country) extends AnyVal
/** `CDP_BROWSER_BIN` — the browser the page tests drive over CDP. */
final case class CdpBrowserBinary(value: Path) extends AnyVal
/** `KINOWO_OG_BASE` — the origin the share-card generator screenshots. */
opaque type OgCardBaseUrl = String
object OgCardBaseUrl { def apply(value: String): OgCardBaseUrl = value; extension (x: OgCardBaseUrl) def value: String = x; given CanEqual[OgCardBaseUrl, OgCardBaseUrl] = CanEqual.derived }
/** `KINOWO_OG_OUT` — where the share-card generator writes its images. */
final case class OgCardOutputDirectory(value: Path) extends AnyVal
/** `KINOWO_OG_HOME_CITY` — the city slug the landing share card shows. */
opaque type OgCardHomeCity = String
object OgCardHomeCity { def apply(value: String): OgCardHomeCity = value; extension (x: OgCardHomeCity) def value: String = x; given CanEqual[OgCardHomeCity, OgCardHomeCity] = CanEqual.derived }
/** `KINOWO_OG_PROXY_PORT` — a single residential proxy port the generator pins. */
opaque type OgCardProxyPort = Int
object OgCardProxyPort { def apply(value: Int): OgCardProxyPort = value; extension (x: OgCardProxyPort) def value: Int = x; given CanEqual[OgCardProxyPort, OgCardProxyPort] = CanEqual.derived }
/** `KINOWO_OG_PROXY_HOST` — the residential proxy host the generator routes through. */
opaque type OgCardProxyHost = String
object OgCardProxyHost { def apply(value: String): OgCardProxyHost = value; extension (x: OgCardProxyHost) def value: String = x; given CanEqual[OgCardProxyHost, OgCardProxyHost] = CanEqual.derived }
/** `java.home` — the running JDK's installation directory. */
final case class JavaHome(value: Path) extends AnyVal {
  /** An executable the JDK ships in its `bin/` (`java`, `keytool`). */
  def binary(name: String): Path = value.resolve("bin").resolve(name)
}
/** `java.class.path` — the running JVM's class path entries. */
final case class JavaClassPath(value: Seq[Path]) extends AnyVal
