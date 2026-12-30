package services

import settings.{MongoConnectionSettings, MongoTuning}

import tools.{ManualScheduler, MutableClock, SpecThreadPools}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.TimeUnit.MILLISECONDS
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import tools.SpecCleanup.afterwards
import ratchets.testsupport.ThePoint.thePoint

/**
 * The boot-failure contract: with `required = services.MongoRequirement.Required` (production), a missing
 * or unreachable Mongo must throw out of construction so the app refuses to
 * start. With `required = services.MongoRequirement.Optional` (dev / tests) the same conditions disable
 * the connection and `database` is `None`.
 *
 * Both failure cases use inputs that fail synchronously (absent URI, or a
 * malformed connection string the driver rejects on parse), so no test here
 * touches the network or waits on the connect probe.
 */
class MongoConnectionSpec extends AnyFlatSpec with Matchers {

  // `mongodb://`-less string → the driver rejects it on parse, before any IO.
  private val MalformedUri = "not-a-mongo-uri"

  "MongoConnection with required = services.MongoRequirement.Required" should "throw when MONGODB_URI is absent" in {
    val exception = intercept[IllegalStateException] {
      new MongoConnection(settings.MongoConnectionSettings(None, settings.MongoDatabaseName("kinowo")), services.MongoRequirement.Required)
    }
    thePoint {
      exception.getMessage should include ("required")
    }
  }

  it should "throw when the connection can't be established" in {
    val exception = intercept[IllegalStateException] {
      new MongoConnection(settings.MongoConnectionSettings(Some(settings.MongoUri(MalformedUri)), settings.MongoDatabaseName("kinowo")), services.MongoRequirement.Required)
    }
    thePoint {
      exception.getMessage should include ("required")
    }
  }

  // A MISCONFIGURED Mongo and an UNREACHABLE one are different failures and must
  // be handled differently. Aborting boot is right for the first (nothing will
  // ever fix itself) and actively harmful for the second: the 2026-07-18 outage
  // was four web machines crash-looping against an overloaded Mongo, each restart
  // re-running the heavy boot hydrates and keeping the cluster too busy to
  // recover. Refusing to start is what made a slow dependency a total outage —
  // the process never binds port 9000, so nothing serves, and the loop is
  // self-sustaining. Binding the port and serving degraded lets the cluster
  // recover and the retry reconnect.
  "the boot-failure classifier" should "treat a server-selection timeout as transient" in {
    val timeout = new com.mongodb.MongoTimeoutException("Timed out while waiting for a server")
    MongoConnection.isTransient(timeout).shouldBe(true)
  }

  it should "treat a socket read timeout as transient" in {
    val socketTimeout = new com.mongodb.MongoSocketReadTimeoutException(
      "Timeout while receiving message",
      new com.mongodb.ServerAddress("kinowo-mongo.internal", 27017),
      new java.io.IOException("read timed out"))
    MongoConnection.isTransient(socketTimeout).shouldBe(true)
  }

  it should "treat a malformed connection string as PERMANENT (nothing will fix it)" in {
    MongoConnection.isTransient(new IllegalArgumentException("not a mongo uri")).shouldBe(false)
  }

  it should "treat an authentication failure as PERMANENT" in {
    val security = new com.mongodb.MongoSecurityException(
      com.mongodb.MongoCredential.createCredential("u", "kinowo", "p".toCharArray),
      "auth failed",
      new java.io.IOException("bad credentials"))
    MongoConnection.isTransient(security).shouldBe(false)
  }

  // Port 1 is reserved and refuses/blackholes immediately, so the probe fails fast without touching a real cluster.
  private val unreachable = MongoConnectionSettings(
    uri                    = Some(settings.MongoUri("mongodb://127.0.0.1:1/?connectTimeoutMS=150&socketTimeoutMS=150")),
    database               = settings.MongoDatabaseName("kinowo"),
    tuning                 = MongoTuning.Default.copy(probeTimeout = settings.MongoProbeTimeout(3.seconds)),
    serverSelectionTimeout = Some(settings.MongoServerSelectionTimeout(200.millis)))

  // The behavioural gate: an unreachable-but-well-formed Mongo must NOT abort boot
  // even when `required`.
  "MongoConnection with required = services.MongoRequirement.Required against an UNREACHABLE server" should
    "start degraded rather than refuse to boot" in {
    val connection = new MongoConnection(unreachable, services.MongoRequirement.Required)
    afterwards(connection.close()) {
      withClue("an unreachable Mongo must leave the app bootable (port bound, degraded) — not crash-loop: ") {
        connection.database shouldBe None
      }
    }
  }

  // Both ERRORs are what an operator acts on (infra's WorkerErrorLogRate / WebErrorLogRate): the first says the process serves
  // degraded and will ask for a restart, the second that a Mongo configured as required is not in use at all.
  it should "log its start-degraded boot at ERROR, naming the database and why" in {
    val lines = tools.LogCapture.errorsThisThread("services.MongoConnection") {
      new MongoConnection(unreachable, services.MongoRequirement.Required).close()
    }
    lines should have size 1
    lines.head should startWith ("MongoConnection to kinowo is UNREACHABLE (")
    lines.head should include (") — starting DEGRADED rather than crash-looping; retrying in the background.")
  }

  "MongoConnection with required = services.MongoRequirement.Optional" should "log a connection that cannot be established at ERROR, saying it is disabled" in {
    val lines = tools.LogCapture.errorsThisThread("services.MongoConnection") {
      new MongoConnection(settings.MongoConnectionSettings(Some(settings.MongoUri(MalformedUri)), settings.MongoDatabaseName("kinowo")), services.MongoRequirement.Optional).close()
    }
    lines should have size 1
    lines.head should startWith ("MongoConnection init failed (")
    lines.head should include (") — disabled.")
  }

  // The background reconnect runs on a managed scheduler, stepped here: the first attempt is five seconds out, a failed one asks
  // for the next at double the wait up to a minute, and close() shuts the scheduler so nothing probes after it (it used to be a
  // raw thread sleeping up to a minute past the close).
  it should "retry on a scheduler at doubling waits, and stop it on close" in {
    val clock     = new MutableClock(java.time.Instant.EPOCH)
    val scheduler = new ManualScheduler(clock)
    val connection = new MongoConnection(unreachable, services.MongoRequirement.Required, threadPools = SpecThreadPools.scheduling(scheduler))
    try {
      connection.database shouldBe None
      scheduler.isShutdown shouldBe false
      scheduler.pendingDueMillis shouldBe Seq(5000L)                        // the first attempt, five seconds out
      scheduler.advance(java.time.Duration.ofSeconds(5))                    // attempt 1 fails, asks for 10 s more
      scheduler.pendingDueMillis shouldBe Seq(15000L)
      scheduler.advance(java.time.Duration.ofSeconds(10))                   // attempt 2 fails, asks for 20 s
      scheduler.pendingDueMillis shouldBe Seq(35000L)
      scheduler.advance(java.time.Duration.ofSeconds(20))                   // attempt 3 fails, asks for 40 s
      scheduler.pendingDueMillis shouldBe Seq(75000L)
      scheduler.advance(java.time.Duration.ofSeconds(40))                   // attempt 4 fails: 80 s capped to a minute
      scheduler.pendingDueMillis shouldBe Seq(135000L)
      connection.database shouldBe None
    } finally connection.close()
    thePoint {
      scheduler.isShutdown shouldBe true
    }
  }

  "MongoConnection with required = services.MongoRequirement.Optional" should "disable (database None) when MONGODB_URI is absent" in {
    val connection = new MongoConnection(settings.MongoConnectionSettings(None, settings.MongoDatabaseName("kinowo")), services.MongoRequirement.Optional)
    afterwards(connection.close()) {
      connection.database shouldBe None
    }
  }

  it should "disable (database None) when the connection can't be established" in {
    val connection = new MongoConnection(settings.MongoConnectionSettings(Some(settings.MongoUri(MalformedUri)), settings.MongoDatabaseName("kinowo")), services.MongoRequirement.Optional)
    afterwards(connection.close()) {
      connection.database shouldBe None
    }
  }

  // fromUri builds a SECOND connection from an explicit URI (the /debug local
  // read-mirror, MONGODB_MOVIES_MIRROR_URI) rather than MONGODB_URI. Wiring
  // builds it with required = services.MongoRequirement.Optional so a bad/unreachable mirror degrades to the
  // prod connection (database None → fall back) instead of blocking boot — only
  // /debug needs it.
  "MongoMirror.fromUri with required = services.MongoRequirement.Optional" should "disable (database None) on an unusable URI instead of throwing" in {
    val connection = new MongoConnection(settings.MongoMirror.fromUri(settings.MirrorMongoUri(MalformedUri), settings.MongoDatabaseName("kinowo"), MongoTuning.Default), services.MongoRequirement.Optional)
    afterwards(connection.close()) {
      connection.database shouldBe None
    }
  }

  "MongoMirror.fromUri with required = services.MongoRequirement.Required" should "throw on an unusable URI" in {
    val exception = intercept[IllegalStateException] {
      new MongoConnection(settings.MongoMirror.fromUri(settings.MirrorMongoUri(MalformedUri), settings.MongoDatabaseName("kinowo"), MongoTuning.Default), services.MongoRequirement.Required)
    }
    thePoint {
      exception.getMessage should include ("required")
    }
  }

  // The mirror's database comes from its URI's own path, NOT MONGODB_DB — so the
  // /debug mirror (`…/kinowo_prod_mirror`) can live in a different database than
  // the app's working db (used by the prod connection).
  "MongoMirror.databaseFromUri" should "take the database from the URI path" in {
    settings.MongoMirror.databaseFromUri(
      "mongodb://127.0.0.1:28017/kinowo_prod_mirror?directConnection=true", "fallback") shouldBe "kinowo_prod_mirror"
  }

  it should "fall back to the given database when the URI names no database" in {
    settings.MongoMirror.databaseFromUri("mongodb://127.0.0.1:28017/?directConnection=true", "fallback") shouldBe "fallback"
  }

  // Wire compression earns its CPU only on a SLOW link (the local flyctl proxy
  // tunnel / a loopback mirror), where transfer bytes dominate. Over a direct 6PN
  // link (prod worker/web → `*.internal` mongo) the hop is fast + already
  // encrypted, so zlib would only burn CPU on the driver's async-IO threads for
  // bandwidth we don't need. So: zlib for loopback, none for a remote host, and a
  // URI-named `compressors=` always wins.
  private val ValidUri  = "mongodb://user:pass@127.0.0.1:27017/kinowo?authSource=kinowo"
  private val RemoteUri = "mongodb://user:pass@kinowo-mongo.internal:27017/kinowo?authSource=kinowo"

  "MongoConnectionSettings.driverSettings" should "force zlib for a loopback link (the local proxy tunnel) when the URI names none" in {
    val names = MongoConnectionSettings.driverSettings(ValidUri).getCompressorList.asScala.map(_.getName)
    names should contain ("zlib")
  }

  it should "leave compression OFF over a direct 6PN link (fast + encrypted, so zlib would only burn CPU)" in {
    MongoConnectionSettings.driverSettings(RemoteUri).getCompressorList.asScala.map(_.getName) shouldBe empty
  }

  it should "respect compressors the URI specifies rather than forcing zlib" in {
    val names = MongoConnectionSettings
      .driverSettings(ValidUri + "&compressors=snappy")
      .getCompressorList.asScala.map(_.getName)
    names should contain ("snappy")
    names should not contain "zlib"
  }

  // Socket I/O uses the driver's DEFAULT transport (JDK NIO2), so no TransportSettings
  // is applied. We briefly routed it through Netty native-epoll to escape a suspected
  // `sun.nio.ch` selector spin, but that was a red herring — the CPU-credit floor was
  // read-model projection cost, not an epoll spin (the fix was offloading projection off
  // the I/O threads + making it cheap). Reverting to the default drops the netty dep;
  // `getTransportSettings` is now null.
  // The driver defaults to 100 connections per client, and mongod costs ~1 MB of RSS
  // each. Every app holds its own pool against ONE 962 MB mongod (doubling while a
  // rolling deploy runs old and new machines), so the default lets a handful of clients
  // reserve the whole box — which is what exhausted it on 2026-07-18 and, because web
  // boot hydrates off Mongo, stretched boots past flyctl's health-check wait and failed
  // the deploys. Capping the pool is the lever, so its value is pinned here.
  "MongoConnectionSettings.driverSettings" should "bound the connection pool well below the driver's default of 100" in {
    // Asserted against LITERALS, not settings.MongoTuning.DefaultMaxPoolSize: this must still
    // compile against the un-capped code so it fails on the VALUE (the driver's 100),
    // rather than failing to compile — a green-from-the-start test proves nothing.
    val maxSize = MongoConnectionSettings.driverSettings(ValidUri).getConnectionPoolSettings.getMaxSize
    maxSize shouldBe 25
    maxSize should be <= 30
    maxSize should be > 0
  }

  // The pool cap is resolved from the configuration the root hands over, not a process-global
  // frozen at class init — so a configured value reaches the client settings.
  it should "take the pool cap from the resolved configuration" in {
    val cap = tuning("KINOWO_MONGO_MAX_POOL_SIZE" -> "9").maxPoolSize
    cap shouldBe settings.MongoMaxPoolSize(9)
    MongoConnectionSettings.driverSettings(ValidUri, tuning = MongoTuning.Default.copy(maxPoolSize = cap)).getConnectionPoolSettings.getMaxSize shouldBe 9
    tuning().maxPoolSize shouldBe settings.MongoMaxPoolSize(25)
  }

  it should "let a URI that names its own maxPoolSize win, like compressors" in {
    MongoConnectionSettings
      .driverSettings(ValidUri + "&maxPoolSize=7")
      .getConnectionPoolSettings.getMaxSize shouldBe 7
  }

  // mongod's slow-op log lines and `currentOp` name a client only by the `appName` it sent at the
  // handshake; without one, every web and worker connection looks alike there.
  "MongoConnectionSettings.driverSettings" should "name the process tier and country as the driver's applicationName" in {
    def appName(tier: settings.ProcessTier, vars: (String, String)*) =
      MongoConnectionSettings.driverSettings(ValidUri, tuning = tuning(tier, vars*)).getApplicationName
    appName(settings.ProcessTier.Web, "KINOWO_COUNTRY" -> "pl")                shouldBe "kinowo-web-pl"
    appName(settings.ProcessTier.Worker, "KINOWO_COUNTRIES" -> "de")           shouldBe "kinowo-worker-de"
    appName(settings.ProcessTier.Worker, "KINOWO_COUNTRIES" -> "pl,uk")        shouldBe "kinowo-worker-pl-uk"
    appName(settings.ProcessTier.Tool, "KINOWO_COUNTRY" -> "us")               shouldBe "kinowo-tool-us"
  }

  it should "let a URI that names its own appName win" in {
    MongoConnectionSettings
      .driverSettings(ValidUri + "&appName=mongosh", tuning = tuning(settings.ProcessTier.Web))
      .getApplicationName shouldBe "mongosh"
  }

  // The driver refuses an applicationName over 128 UTF-8 bytes, which would fail the boot.
  "MongoApplicationName" should "cut a name to the driver's 128-byte limit without splitting a character" in {
    settings.MongoApplicationName.of("kinowo-worker-" + "pl-" * 60).value.getBytes("UTF-8").length shouldBe 128
    val multiByte = settings.MongoApplicationName.of("ł" * 100).value
    thePoint {
      multiByte.getBytes("UTF-8").length shouldBe 128
      multiByte shouldBe "ł" * 64
      settings.MongoApplicationName.of("kinowo-web-pl").value shouldBe "kinowo-web-pl"
    }
  }

  "MongoConnectionSettings.driverSettings" should "leave the driver-default transport (no Netty TransportSettings)" in {
    MongoConnectionSettings.driverSettings(ValidUri).getTransportSettings  shouldBe null
    MongoConnectionSettings.driverSettings(RemoteUri).getTransportSettings shouldBe null
  }

  "MongoConnectionSettings.isLoopbackLink" should "recognise loopback hosts (localhost / 127.x / [::1]) and reject a 6PN host" in {
    import com.mongodb.ConnectionString
    def loopback(uri: String) = MongoConnectionSettings.isLoopbackLink(new ConnectionString(uri))
    loopback("mongodb://127.0.0.1:27017/db")               shouldBe true
    loopback("mongodb://localhost:27017/db")               shouldBe true
    loopback("mongodb://[::1]:27017/db")                   shouldBe true
    loopback("mongodb://kinowo-mongo.internal:27017/db")   shouldBe false
    loopback("mongodb://fdaa-0-1-2.flycast:27017/db")      shouldBe false
  }

  // Server-selection cap: the loopback /debug read-mirror passes a short timeout
  // so a down mirror fails fast instead of wedging every read on the driver's
  // 30s default. Prod passes none and keeps that default (the 2026-06-06 incident
  // wants prod tolerant of a slow/recovering node).
  it should "cap server-selection at the given timeout (the /debug mirror) when one is passed" in {
    val timeoutMs = MongoConnectionSettings
      .driverSettings(ValidUri, serverSelectionTimeout = Some(settings.MongoServerSelectionTimeout(3.seconds)))
      .getClusterSettings.getServerSelectionTimeout(MILLISECONDS)
    timeoutMs shouldBe 3000L
  }

  it should "leave the driver-default server-selection timeout (30s) when none is passed (prod)" in {
    val timeoutMs = MongoConnectionSettings
      .driverSettings(ValidUri)
      .getClusterSettings.getServerSelectionTimeout(MILLISECONDS)
    timeoutMs shouldBe 30000L
  }

  "MongoMirror.Timeout" should "be far below the prod default so a dead mirror fails fast" in {
    _root_.settings.MongoMirror.Timeout should be < settings.MongoTuning.DefaultProbeTimeout
    _root_.settings.MongoMirror.Timeout.toSeconds should be <= 5L
  }

  // The mode/opt-out → required policy used by Wiring.
  "MongoRequirement.of" should "require Mongo outside test mode by default" in {
    MongoRequirement.of(mode = settings.ApplicationMode.Production, optedOut = settings.MongoOptional(false)) shouldBe MongoRequirement.Required
  }

  it should "never require Mongo in test mode" in {
    MongoRequirement.of(mode = settings.ApplicationMode.Test, optedOut = settings.MongoOptional(false)) shouldBe MongoRequirement.Optional
  }

  it should "let a local opt-out disable the requirement outside tests" in {
    MongoRequirement.of(mode = settings.ApplicationMode.Production, optedOut = settings.MongoOptional(true)) shouldBe MongoRequirement.Optional
  }

  // Boot-probe timeout. The old value was a hard-coded 10s; a slow/recovering
  // Mongo blew past it, crash-looped the boot, and Fly stopped the web machine
  // (2026-06-06). It's now `DefaultProbeTimeout` (30s), overridable via
  // `MONGODB_PROBE_TIMEOUT_SECONDS` (resolved into `MongoTuning`).
  "settings.MongoTuning.DefaultProbeTimeout" should "stay above the old 10s ceiling that crash-looped the boot" in {
    settings.MongoTuning.DefaultProbeTimeout.toSeconds should be > 10L
  }

  private def tuning(vars: (String, String)*): MongoTuning = tuning(settings.ProcessTier.Web, vars*)
  private def tuning(tier: settings.ProcessTier, vars: (String, String)*): MongoTuning =
    MongoTuning.from(new settings.ProcessConfiguration(tools.Env.of(vars*)), tier)
  private def probeTimeout(raw: String*): scala.concurrent.duration.FiniteDuration =
    tuning(raw.map("MONGODB_PROBE_TIMEOUT_SECONDS" -> _)*).probeTimeout.value

  "The Mongo probe timeout" should "default when the override is absent" in {
    probeTimeout() shouldBe settings.MongoTuning.DefaultProbeTimeout
  }

  it should "honour a positive second count from the override" in {
    probeTimeout("45") shouldBe 45.seconds
  }

  it should "fall back to the default on non-numeric input" in {
    probeTimeout("soon") shouldBe settings.MongoTuning.DefaultProbeTimeout
  }

  it should "fall back to the default on a non-positive count" in {
    probeTimeout("0")  shouldBe settings.MongoTuning.DefaultProbeTimeout
    probeTimeout("-5") shouldBe settings.MongoTuning.DefaultProbeTimeout
  }

  // ── The /debug mirror's cross-language contract ─────────────────────────────
  // Two halves in different languages have to agree on the mirror: the sync
  // (scripts/local-mirror/*.js) WRITES the mirrored databases and collections,
  // and this Scala side READS them. Nothing at compile time links the two, so a
  // rename or a newly-read collection can silently leave the app pointed at a
  // database the tailer never fills — which degrades to an empty /debug, not an
  // error. These tests are that link.
  private val mirrorTargetsJs =
    scala.io.Source.fromFile("scripts/local-mirror/mirror-targets.js").mkString

  "MongoMirror.databaseFor" should "suffix rather than reuse prod's database name" in {
    // Reusing the name would let a locally-run worker (which defaults to the
    // `kinowo` database on the same instance) write into the mirrored corpus.
    _root_.settings.MongoMirror.databaseFor("kinowo")    shouldBe "kinowo_prod_mirror"
    _root_.settings.MongoMirror.databaseFor("kinowo_uk") shouldBe "kinowo_uk_prod_mirror"
    _root_.settings.MongoMirror.databaseFor("kinowo")    should not be "kinowo"
  }

  it should "derive the same name the sync script writes to" in {
    // mirror-targets.js: `function mirrorDbFor(prodDb) { return prodDb + "_suffix"; }`
    val jsSuffix = """return\s+prodDb\s*\+\s*"([^"]+)"""".r
      .findFirstMatchIn(mirrorTargetsJs).map(_.group(1))
    withClue("mirror-targets.js no longer defines mirrorDbFor as a suffix concat: ") {
      jsSuffix shouldBe defined
    }
    _root_.settings.MongoMirror.databaseFor("kinowo_de") shouldBe s"kinowo_de${jsSuffix.get}"
  }

  it should "have the sync mirror every collection the /debug stacks read" in {
    // The sync and `DebugMirror.Collections` read ONE file (debug-mirror-collections.json),
    // so they cannot drift; what can still drift is a reader's collection constant against
    // that file. A collection missing from the sync reads as permanently EMPTY rather than
    // failing: `movie_slots` rendered every /debug film slot-less, `web_movies` /
    // `web_screenings` left `/debug/readmodel` blank for every non-boot country — silently.
    // Each reader Wiring points at the mirror connection is listed here by its OWN constant.
    val read = Set(
      services.movies.MovieRepository.Collection, services.movies.ScreeningsRepository.Collection,
      services.movies.SlotsRepository.Collection, services.attempts.EnrichmentAttempts.Collection,
      services.cadence.RatingCadenceReader.Collection,
      services.readmodel.MongoReadModelRepository.MoviesCollection,
      services.readmodel.MongoReadModelRepository.ScreeningsCollection,
      DebugMirror.IdentityFamilies, DebugMirror.VenuePages, DebugMirror.IdentityListings, DebugMirror.TmdbFilms,
      DebugMirror.FamilyAnswers, DebugMirror.IdentityTraces, DebugMirror.IdentityStaging)
    withClue(s"debug-mirror-collections.json carries ${DebugMirror.Collections} but /debug reads $read: ") {
      (read -- DebugMirror.Collections) shouldBe empty
    }
  }

  it should "have the sync script read the same file, so no list is kept in two places" in {
    // mirror-targets.js derives MIRRORED_COLLECTIONS from the JSON; a literal list creeping back
    // into it would be the second copy this file exists to remove.
    mirrorTargetsJs should include (DebugMirror.ListResource)
    mirrorTargetsJs should not include "\"movies\""
  }

  it should "mirror the scrape archive, so a local replay has something to replay" in {
    // `cinema_scrapes` is the odd one out in this list: it backs no /debug page.
    // It is here because it is the corpus you reach for when a scrape looks
    // wrong — the last listing each cinema actually produced — and pulling it
    // over the tunnel row by row is exactly the latency the mirror exists to
    // remove. Named explicitly rather than left to the set-difference above,
    // which only catches a collection some reader ALREADY names.
    DebugMirror.Collections should contain (services.scrapes.ScrapeArchiveRepository.Collection)
  }

  it should "mirror the uptime buckets, so the white-cinema sweep can classify venues locally" in {
    // Like `cinema_scrapes`, no /debug page reads `uptimeBuckets`: the scheduled
    // white-cinema investigation replays `/uptime`'s classification over them from
    // the mirror (the page is admin-gated, prod Mongo is off limits). Absent from the
    // sync, every mirror holds none and the sweep silently loses its bucket history.
    DebugMirror.Collections should contain (UptimeMonitor.Collection)
  }

  it should "mirror the venues' fallback state, so the white-cinema sweep can tell fallback-served from white" in {
    // Read beside `uptimeBuckets` by the scheduled white-cinema investigation: `/uptime`'s
    // fallback section is admin-gated, so without the mirror a venue served via Filmweb
    // (or Flicks) is indistinguishable from one that lost its programme.
    DebugMirror.Collections should contain (services.fallback.MongoFallbackStore.CollectionName)
  }
}
