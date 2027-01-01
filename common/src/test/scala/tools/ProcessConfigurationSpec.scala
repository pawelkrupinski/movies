package tools

import settings.*
import models.{CitySlug, Country}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import settings.MongoAddress
import testsupport.RepoRoot

import java.nio.file.{Files, Path}
import scala.concurrent.duration.*
import ratchets.testsupport.ThePoint.thePoint

/** The typed values a `main` hands down, resolved from an `Env` — driven here over maps, so
 *  nothing in this spec reads (or writes) the real process. */
class ProcessConfigurationSpec extends AnyFlatSpec with Matchers {

  private def resolvedFrom(vars: (String, String)*) = new ProcessConfiguration(Env.of(vars*))

  "ProcessConfiguration" should "resolve the serving country and the Mongo address" in {
    val resolved = resolvedFrom("KINOWO_COUNTRY" -> "uk", "MONGODB_URI" -> "mongodb://probe:1", "MONGODB_DB" -> "kinowo_probe")
    resolved.country      shouldBe Country.UnitedKingdom
    resolved.mongoAddress shouldBe MongoAddress(Some(MongoUri("mongodb://probe:1")), Some(MongoDatabaseName("kinowo_probe")))
    resolvedFrom().country shouldBe Country.default
    resolvedFrom().mongoAddress shouldBe MongoAddress.Disabled
  }

  it should "resolve the review labels file only from REVIEW_LABELS_FILE, never from the working directory" in {
    resolvedFrom("REVIEW_LABELS_FILE" -> "/tmp/wt/identity-judgements.tsv").reviewLabelsFile shouldBe Some(ReviewLabelsFile(Path.of("/tmp/wt/identity-judgements.tsv")))
    resolvedFrom().reviewLabelsFile shouldBe None
    resolvedFrom("REVIEW_LABELS_FILE" -> "  ").reviewLabelsFile shouldBe None
  }

  it should "resolve the Wikidata User-Agent from WIKIDATA_USER_AGENT, else a generic client name" in {
    resolvedFrom("WIKIDATA_USER_AGENT" -> "kinowo-dev/1.0 (+https://example.test)").wikidataUserAgent shouldBe
      settings.WikidataUserAgent("kinowo-dev/1.0 (+https://example.test)")
    resolvedFrom().wikidataUserAgent shouldBe settings.WikidataUserAgent.Default
    settings.WikidataUserAgent.Default.value should not include "@"
  }

  it should "resolve the identity retention window in days, its default for an unset or unusable value" in {
    import scala.concurrent.duration.*
    val default = IdentityRetentionWindow(7.days)
    resolvedFrom().identityRetentionWindow(default) shouldBe default
    resolvedFrom("KINOWO_IDENTITY_RETENTION_DAYS" -> "90").identityRetentionWindow(default) shouldBe IdentityRetentionWindow(90.days)
    resolvedFrom("KINOWO_IDENTITY_RETENTION_DAYS" -> "-3").identityRetentionWindow(default) shouldBe default
    IdentityRetentionWindow(2.days).duration shouldBe java.time.Duration.ofDays(2)
  }

  it should "resolve a worker's countries, skipping and naming unknown codes" in {
    val resolved = resolvedFrom("KINOWO_COUNTRIES" -> "uk, xx ,de")
    resolved.workerCountries shouldBe WorkerCountries(Seq(Country.UnitedKingdom, Country.Germany))
    resolved.unknownCountryCodes shouldBe Seq(UnknownCountryCode("xx"))
    resolvedFrom("KINOWO_COUNTRIES" -> "xx").workerCountries shouldBe WorkerCountries(Seq(Country.default))
  }

  it should "resolve the commit and the port, with their defaults" in {
    resolvedFrom("COMMIT_SHA" -> "abc123").commit shouldBe CommitSha("abc123")
    resolvedFrom("PORT" -> "9123").healthPort(HealthPort(9000)) shouldBe HealthPort(9123)
    resolvedFrom().commit shouldBe CommitSha("unknown")
    resolvedFrom("PORT" -> "not-a-port").healthPort(HealthPort(9000)) shouldBe HealthPort(9000)
  }

  it should "resolve the run id scripts/source-refresh started the process for, none when unset or blank" in {
    resolvedFrom("KINOWO_SOURCE_REFRESH_RUN" -> "a1").sourceRefreshRun shouldBe Some(settings.SourceRefreshRun("a1"))
    resolvedFrom("KINOWO_SOURCE_REFRESH_RUN" -> " ").sourceRefreshRun shouldBe None
    resolvedFrom().sourceRefreshRun shouldBe None
  }

  it should "map APP_MODE onto the application modes, refusing one it does not know" in {
    resolvedFrom("APP_MODE" -> "prod").applicationMode shouldBe Some(ApplicationMode.Production)
    resolvedFrom("APP_MODE" -> "Development").applicationMode shouldBe Some(ApplicationMode.Development)
    resolvedFrom().applicationMode shouldBe None
    an[IllegalArgumentException] should be thrownBy resolvedFrom("APP_MODE" -> "staging").applicationMode
  }

  it should "split PATH into the directories an executable is looked for in" in {
    val separator = java.io.File.pathSeparator
    resolvedFrom("PATH" -> s"/opt/homebrew/bin$separator$separator/usr/bin").executableSearchPath shouldBe
      ExecutableSearchPath(Seq(Path.of("/opt/homebrew/bin"), Path.of("/usr/bin")))
    resolvedFrom().executableSearchPath shouldBe ExecutableSearchPath(Nil)
  }

  it should "give each credential its own type, absent when unset" in {
    val resolved = resolvedFrom("TMDB_API_KEY" -> "tmdb", "OMDB_API_KEY" -> "omdb", "GOOGLE_CLIENT_ID" -> "google")
    resolved.tmdbApiKey shouldBe Some(TmdbApiKey("tmdb"))
    resolved.omdbApiKey shouldBe Some(OmdbApiKey("omdb"))
    resolved.googleClientId shouldBe Some(GoogleClientId("google"))
    resolved.zyteApiKey shouldBe None
    resolvedFrom("ZYTE_API_KEY" -> "  ").zyteApiKey shouldBe None
  }

  it should "resolve the scraping and Facebook credentials each to its own type" in {
    val resolved = resolvedFrom("ZYTE_API_KEY" -> "zyte", "FACEBOOK_APP_ID" -> "app", "FACEBOOK_APP_SECRET" -> "secret",
      "KINOWO_GITHUB_DISPATCH_TOKEN" -> "dispatch")
    resolved.zyteApiKey shouldBe Some(ZyteApiKey("zyte"))
    resolved.facebookAppId shouldBe Some(FacebookAppId("app"))
    resolved.facebookAppSecret shouldBe Some(FacebookAppSecret("secret"))
    resolved.githubDispatchToken shouldBe Some(GitHubDispatchToken("dispatch"))
  }

  it should "parse the admin allowlist and the scrape cities" in {
    resolvedFrom("ADMIN_ALLOWLIST" -> "a@x.pl, b@x.pl,").adminAllowlist shouldBe AdminAllowlist(Set("a@x.pl", "b@x.pl"))
    resolvedFrom().adminAllowlist shouldBe AdminAllowlist(Set.empty)
    resolvedFrom("KINOWO_SCRAPE_CITIES" -> " Poznan , wroclaw ,").scrapeCitySlugs shouldBe Some(ScrapeCitySlugs(Set(CitySlug("poznan"), CitySlug("wroclaw"))))
    resolvedFrom("KINOWO_SCRAPE_CITIES" -> " , ").scrapeCitySlugs shouldBe None
  }

  it should "route an alerter only when its token and a numeric chat are both set, naming what is missing" in {
    resolvedFrom("TELEGRAM_BOT_TOKEN" -> "bot", "KINOWO_FALLBACK_TG_CHAT_ID" -> "-100", "KINOWO_FALLBACK_TG_TOPIC_ID" -> "7")
      .telegramRoute(AlertRoute.FilmwebFallback) shouldBe Right(TelegramRoute(TelegramBotToken("bot"), TelegramChatId(-100L), Some(TelegramTopicId(7L))))
    resolvedFrom("KINOWO_FILMWEB_DROP_TG_CHAT_ID" -> "chat").telegramRoute(AlertRoute.FilmwebDrop) shouldBe
      Left(Seq(MissingSetting("TELEGRAM_BOT_TOKEN"), MissingSetting("KINOWO_FILMWEB_DROP_TG_CHAT_ID (not a number)")))
  }

  it should "read a tuning knob, falling back to the caller's default for an unusable value" in {
    resolvedFrom("KINOWO_SCRAPE_TASKS_PER_VENUE" -> "3").scrapeTasksPerVenue(ScrapeTasksPerVenue(1)) shouldBe ScrapeTasksPerVenue(3)
    resolvedFrom("KINOWO_SCRAPE_TASKS_PER_VENUE" -> "0").scrapeTasksPerVenue(ScrapeTasksPerVenue(1)) shouldBe ScrapeTasksPerVenue(1)
    resolvedFrom("KINOWO_OMDB_BACKFILL_INTERVAL_SECONDS" -> "90").omdbBackfillInterval(OmdbBackfillInterval(5.minutes)) shouldBe OmdbBackfillInterval(90.seconds)
    resolvedFrom().scrapeFreshness(ScrapeFreshness(3.hours)) shouldBe ScrapeFreshness(3.hours)
    resolvedFrom("KINOWO_OCINE_PACE_MS" -> "900").hostPace(PaceKnob.Ocine, HostPace(java.time.Duration.ofMillis(500))) shouldBe
      HostPace(java.time.Duration.ofMillis(900))
  }

  // A count past Int's range is unusable like any other bad value: read as a Long and narrowed,
  // 3000000000 wrapped to a NEGATIVE per-tick cap instead of falling back to the default.
  it should "fall back to the default for a per-tick enqueue cap past Int's range" in {
    val resolved = resolvedFrom("KINOWO_ENRICHMENT_MAX_ENQUEUE_PER_TICK" -> "3000000000", "KINOWO_DETAIL_MAX_ENQUEUE_PER_TICK" -> "3000000000")
    resolved.enrichmentMaxEnqueuePerTick(EnrichmentMaxEnqueuePerTick(250)) shouldBe EnrichmentMaxEnqueuePerTick(250)
    resolved.detailMaxEnqueuePerTick(DetailMaxEnqueuePerTick(50)) shouldBe DetailMaxEnqueuePerTick(50)
    resolvedFrom("KINOWO_DETAIL_MAX_ENQUEUE_PER_TICK" -> "70").detailMaxEnqueuePerTick(DetailMaxEnqueuePerTick(50)) shouldBe DetailMaxEnqueuePerTick(70)
  }

  // Numeric knobs list on /admin/config as numbers with their defaults, so an admin sees what a
  // value falls back to. These two once read through the untyped `get`, which lists a bare
  // string with no default.
  it should "list the Mongo probe timeout and boot-hydrate attempts as numeric knobs with their defaults" in {
    val resolved = resolvedFrom("MONGODB_PROBE_TIMEOUT_SECONDS" -> "45", "KINOWO_BOOT_HYDRATE_MAX_ATTEMPTS" -> "4")
    resolved.mongoProbeTimeout(MongoProbeTimeout(30.seconds)) shouldBe MongoProbeTimeout(45.seconds)
    resolved.bootHydrateMaxAttempts shouldBe BootHydrateMaxAttempts(4)
    resolved.env.knobs.map(knob => knob.key -> (knob.kind, knob.default)).toMap shouldBe Map(
      "MONGODB_PROBE_TIMEOUT_SECONDS"    -> (Env.Kind.Long, Some("30")),
      "KINOWO_BOOT_HYDRATE_MAX_ATTEMPTS" -> (Env.Kind.Int, Some("0")))
    resolvedFrom("MONGODB_PROBE_TIMEOUT_SECONDS" -> "0").mongoProbeTimeout(MongoProbeTimeout(30.seconds)) shouldBe MongoProbeTimeout(30.seconds)
    resolvedFrom("KINOWO_BOOT_HYDRATE_MAX_ATTEMPTS" -> "-2").bootHydrateMaxAttempts shouldBe BootHydrateMaxAttempts(0)
  }

  // The commit, the port and PATH are facts about the process, not knobs an admin flips —
  // they must not appear on /admin/config as if they were.
  it should "not register process facts as admin-page knobs" in {
    val resolved = resolvedFrom("COMMIT_SHA" -> "abc", "PORT" -> "1", "PATH" -> "/bin", "APP_MODE" -> "dev")
    resolved.commit; resolved.healthPort(HealthPort(9000)); resolved.executableSearchPath; resolved.applicationMode
    resolved.env.knobs shouldBe empty
  }

  /**
   * Every configuration value comes out as a type of its own, so the compiler decides what
   * may be passed where. Checked on the SOURCE, since a value class erases to its underlying
   * type in the bytecode a reflective check would read: no accessor of the resolver may be
   * declared as a bare String, number, Boolean, duration, URI or Path — alone or inside an
   * Option / Seq / Set / Either.
   */
  "Every ProcessConfiguration and HarnessConfiguration accessor" should "return a dedicated type, never a bare String, number, duration, URI or Path" in {
    // The harness's resolver lives in testkit (no deployed process reads it); the rule is the same one.
    val Bare = """\b(String|Int|Long|Double|Float|Boolean|Duration|FiniteDuration|URI|Path)\b""".r
    def accessors(file: String, name: String): Seq[(String, String)] = {
      val source = Files.readString(RepoRoot.dir.toPath.resolve(file))
      val body   = source.substring(source.indexOf(s"final class $name"), source.indexOf(s"object $name"))
      """(?m)^  def (\w+)(?:\([^)]*\))?\s*:\s*([^=]+?)\s*=""".r.findAllMatchIn(body).map(m => m.group(1) -> m.group(2).trim).toSeq
    }
    val process = accessors("common/src/main/scala/settings/ProcessConfiguration.scala", "ProcessConfiguration")
    val harness = accessors("testkit/src/main/scala/settings/HarnessConfiguration.scala", "HarnessConfiguration")
    withClue("process accessors seen: " + process.map(_._1).mkString(", ") + "\n")(process.size should be > 60)
    withClue("harness accessors seen: " + harness.map(_._1).mkString(", ") + "\n")(harness.size should be > 40)
    val untyped = (process ++ harness).collect { case (name, declared) if Bare.findFirstIn(declared).isDefined => s"$name: $declared" }
    thePoint {
      withClue("give each its own `final case class X(value: …) extends AnyVal` in `ConfigurationValues` / `HarnessValues`: ")(untyped shouldBe empty)
    }
  }
}
