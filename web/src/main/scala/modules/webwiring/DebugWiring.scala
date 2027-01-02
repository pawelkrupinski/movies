package modules.webwiring

import tools.DriverEquality.given

import controllers.{CadenceController, CorpusListing, DebugController, DebugCountries, DebugReadModelController, DebugReadModels, DebugStack, DebugStreamController, RefreshingSnapshot, FileSnapshotStore, RehydrateController, SnapshotStore, TuneController}
import play.api.Mode
import services.readmodel.MongoReadModelRepository
import services.{MongoConnection, ServiceTags}

/** ── /debug ────────────────────────────────────────────────────────────────
 *  The dev-only corpus inspector: one `DebugStack` of read-only views per
 *  country, the boot country's on the serving connection (or its local mirror)
 *  and, in Dev, one per switchable country on a shared client. */
trait DebugWiring { self: Wiring =>

  // Read-only view of the worker-written `rating_cadence` collection for the
  // dev-only /debug/cadence page. Read from the MIRROR alongside `movies`: both
  // this and the attempt log below are read per /debug row-expand, so leaving
  // them on the prod tunnel would keep two ~110ms round-trips on a page whose
  // corpus read is already a LAN hop. They're mirrored collections, so this is
  // the same data, locally.
  lazy val ratingCadenceReader: services.cadence.RatingCadenceReader =
    new services.cadence.MongoRatingCadenceReader(movieMirrorConnection.database)
  // Whether the /debug stacks below are reading a COPY. Gates the navbar's
  // mirror-age badge: with no mirror configured every page reads the source, so
  // there is nothing that could be behind and nothing to render.
  private lazy val readingThroughMirror: Boolean = processConfiguration.mirrorMongoUri.isDefined
  // How far behind that copy is. A sync that stops serves a page which renders,
  // times itself `now`, and is silently hours old — so the pages say their own
  // age (controllers.MirrorFreshness).
  private def mirrorFreshnessOf(connection: MongoConnection): controllers.MirrorFreshness =
    if readingThroughMirror then new controllers.MongoMirrorFreshness(connection.database)
    else controllers.MirrorFreshness.notMirrored
  // Read-only view of the worker-written `enrichment_attempts` collection — the
  // last fetch per (source, film) behind the /debug row's expand section.
  lazy val enrichmentAttemptReader: services.attempts.EnrichmentAttemptReader =
    new services.attempts.MongoEnrichmentAttemptStore(movieMirrorConnection.database)

  // ── Dev-only per-country /debug data ─────────────────────────────────────────
  // The /debug pages read ONE country's Mongo db. In prod that's this
  // deployment's country (`bootDebugStack`). Locally in Dev the navbar's country
  // switch stays SAME-ORIGIN (`?country=xx`) and selects a per-country stack here,
  // instead of navigating to the other country's PROD host (which serves prod
  // mode and 404s every /debug route). Each extra country reads its OWN database
  // (`country.mongoDb`, NOT the MONGODB_DB override — that would pin every country
  // to one db) off ONE shared MongoClient, so N countries add N database views,
  // not N connection pools. When the read-mirror is configured those views come
  // from the MIRROR (which holds every country's db, not just the boot one), so
  // `?country=uk` is as fast as the boot country instead of paying the tunnel's
  // ~110ms per round-trip; unset → the MAIN Mongo, as before.
  //
  // The mirror is read UNCONDITIONALLY once configured, so a collection its sync
  // doesn't carry reads as permanently EMPTY — a blank page, no error. POINTING A
  // NEW READER HERE MEANS ADDING ITS COLLECTION TO `debug-mirror-collections.json`
  // (`services.DebugMirror`), the one list the sync reads too; `MongoConnectionSpec` holds the readers' names to it.
  //
  // Each stack's whole-collection reads (the corpus listing; for a switched-to
  // country also its read-model dump) are `RefreshingSnapshot`s: re-reading them
  // per request made every country switch 4–10 s (US: 105k slots, 100k read-model
  // screenings, measured off the local mirror). In Dev a ticker keeps them warm —
  // from boot, then every `DebugSnapshotRefresh` — so a switch is a map lookup and
  // what it shows is at most about a minute behind the mirror, an age the navbar
  // badge states. In Dev each snapshot is also kept on disk (`target/`), so a dev
  // reload or a server restart serves the last one at once instead of making the
  // first load of every country wait on a cold read.
  private val DebugSnapshotRefresh = scala.concurrent.duration.DurationInt(60).seconds
  private lazy val debugSnapshotPool = managedResources.executor("debug snapshots")(tools.DaemonExecutors.virtualThreadEC("debug-snapshots"))
  private lazy val debugSnapshotStore: SnapshotStore =
    if environmentMode == Mode.Dev then new FileSnapshotStore(java.nio.file.Paths.get("target", "debug-snapshots"))
    else SnapshotStore.none
  private def debugSnapshot[A](label: String, freshness: controllers.MirrorFreshness)(read: => A): RefreshingSnapshot[A] =
    new RefreshingSnapshot(label, () => read, freshness, refreshAfter = scala.concurrent.duration.DurationInt(15).seconds, clock,
      stopwatch, debugSnapshotStore)(using debugSnapshotPool)

  private lazy val bootDebugListing = debugSnapshot(s"/debug listing ${country.code}", mirrorFreshnessOf(movieMirrorConnection))(
    CorpusListing.read(movieListingReader, movieRepository.normalizer, siteUrls)(using services.evidence.LatestTitleYear.of(clock)))
  private lazy val bootDebugCadence = debugSnapshot(s"/debug/cadence ${country.code}", mirrorFreshnessOf(movieMirrorConnection))(
    ratingCadenceReader.all())
  private lazy val bootDebugStack: DebugStack = new DebugStack(
    country, movieRepository, ratingCadenceReader, enrichmentAttemptReader,
    snapshots = DebugStack.Snapshots(mirrorFreshnessOf(movieMirrorConnection), corpusListing = Some(() => bootDebugListing.get()),
      ratingCadenceSnapshot = Some(() => bootDebugCadence.get())), clock = clock, urls = siteUrls)
  // One shared client for the extra countries: None in prod, when only one country
  // is deployed, or when MONGODB_URI is unset — then there are no extras and the
  // debug switch stays off. The root's `stop()` closes it.
  protected lazy val debugExtraClient: Option[org.mongodb.scala.MongoClient] =
    if environmentMode == Mode.Prod || models.Country.switchable.sizeIs <= 1 then None
    else processConfiguration.mirrorMongoUri
      .map(mirror => tools.MongoClients.shared(settings.MongoMirror.clientSettings(mirror, mongoTuning)))
      .orElse(mongoAddress.clientSettings(mongoTuning).map(tools.MongoClients.shared))
  private lazy val debugExtraStacks: Seq[(models.Country, MongoConnection, DebugStack, Seq[RefreshingSnapshot[?]])] =
    debugExtraClient.toSeq.flatMap { client =>
      models.Country.switchable.filterNot(_ == country).map { country =>
        val conn       = Wiring.debugMirrorConnection(
          processConfiguration.mirrorMongoUri,
          mirror => new MongoConnection(settings.MongoMirror.forDatabase(mirror, country.mongoDb), services.MongoRequirement.Optional, sharedClient = Some(client)),
          new MongoConnection(settings.MongoConnectionSettings.of(mongoAddress.uri, settings.MongoDatabaseName(country.mongoDb), mongoTuning), services.MongoRequirement.Optional, sharedClient = Some(client)))
        // THIS stack's country, not the serving one: /debug reads another
        // country's database, and folding its titles with the serving country's
        // rules would key rows the way no worker ever wrote them.
        val normalizer = services.titles.TitleNormalizer.forCountry(country)
        // Watched: the /debug live view streams the corpus's changes (its cursor position ephemeral).
        val stores     = movieStoreWiring.readOnly(conn.database, normalizer, services.movies.DecodeFailureMetrics.noop)
        val freshness  = mirrorFreshnessOf(conn)
        val listing    = debugSnapshot(s"/debug listing ${country.code}", freshness)(CorpusListing.read(stores.listingReader, normalizer, siteUrls)(using services.evidence.LatestTitleYear.of(clock)))
        val cadence    = debugSnapshot(s"/debug/cadence ${country.code}", freshness)(
          new services.cadence.MongoRatingCadenceReader(conn.database).all())
        val stack = new DebugStack(country, stores.repository,
          new services.cadence.MongoRatingCadenceReader(conn.database),
          new services.attempts.MongoEnrichmentAttemptStore(conn.database),
          snapshots = DebugStack.Snapshots(freshness, corpusListing = Some(() => listing.get()), ratingCadenceSnapshot = Some(() => cadence.get())),
          clock = clock, urls = siteUrls)
        (country, conn, stack, Seq(listing, cadence))
      }
    }
  /** One store per country the /debug pages can show, the boot country's first: each built from that country's mirror
   *  connection (the boot country's `movieMirrorConnection`, then each extra stack's). A per-country /debug view that reads
   *  one store of its own takes it from here instead of repeating the connection list. */
  protected def debugStores[T](store: MongoConnection => T): Seq[T] =
    (movieMirrorConnection +: debugExtraStacks.map(_._2)).map(store)

  lazy val debugCountries: DebugCountries =
    DebugCountries.of(bootDebugStack,
      debugExtraStacks.map { case (country, _, stack, _) => country -> stack }.toMap,
      environmentMode)

  // The warm-up ticker: Dev only — prod 404s every /debug route, and a spec's
  // wiring must not start reading Mongo behind its back. `stop()` shuts it down (`managedResources`), so
  // a dev reload doesn't leave the previous app's ticker reading.
  protected lazy val debugSnapshotTicker: Option[java.util.concurrent.ScheduledExecutorService] =
    Option.when(environmentMode == Mode.Dev) {
      val snapshots = Seq(bootDebugListing, bootDebugCadence) ++ debugExtraStacks.flatMap(_._4)
      val ticker    = managedResources.executor("debug snapshot ticker")(tools.DaemonExecutors.scheduler("debug-snapshot-ticker"))
      // ONE re-read at a time, boot country first: all of them at once (14 reads)
      // contended so hard right after boot that each took 8–60 s instead of ~1 s.
      // A page asking for a cold country doesn't queue behind this — its own read
      // starts immediately.
      // A read that outlasts its wait must not end the schedule: a thrown tick cancels a fixed-delay task for good.
      ticker.scheduleWithFixedDelay(() => tools.ScheduledTick.logged("debug snapshot refresh", play.api.Logger(getClass))(snapshots.foreach(snapshot =>
          scala.concurrent.Await.ready(snapshot.refreshIfOlderThan(DebugSnapshotRefresh), scala.concurrent.duration.DurationInt(2).minutes))),
        0, DebugSnapshotRefresh.toSeconds, java.util.concurrent.TimeUnit.SECONDS)
      ticker
    }

  // The local read-mirror (`MONGODB_MOVIES_MIRROR_URI`), which holds every country's read
  // model: /debug/readmodel reads it in Dev. One client for every country's database; only in
  // Dev, so a spec's wiring (Test) never dials whatever cluster its environment names.
  private lazy val debugMirrorClient: Option[org.mongodb.scala.MongoClient] =
    Option.when(environmentMode == Mode.Dev)(processConfiguration.mirrorMongoUri).flatten.map { mirror =>
      managedResources.register("debug read-model mirror", tools.MongoClients.shared(settings.MongoMirror.clientSettings(mirror)))(_.close())
    }

  lazy val debugReadModels: DebugReadModels = DebugReadModels.of(country, readModelRepository,
    debugMirrorClient.map(client => db => new MongoReadModelRepository(Some(client.getDatabase(db)), stopwatch = stopwatch)),
    freshnessOf = db => debugMirrorClient.fold(controllers.MirrorFreshness.notMirrored)(client =>
      new controllers.MongoMirrorFreshness(Some(client.getDatabase(db)))))

  lazy val debugController  = { val _ = debugSnapshotTicker; new DebugController(controllerComponents, debugCountries, environmentMode,
    cinemaSourceUrls = () => ServiceTags.cinemaUrls(uptimeMonitor.serviceTagsSnapshot()), clock = clock, urls = siteUrls) }
  lazy val cadenceController = { val _ = debugSnapshotTicker; new CadenceController(controllerComponents, debugCountries, environmentMode, clock, urls = siteUrls) }
  lazy val debugReadModelController = new DebugReadModelController(controllerComponents, environmentMode, debugReadModels, clock, urls = siteUrls)
  lazy val tuneController = new TuneController(controllerComponents, environmentMode, cityRequests, urls = siteUrls)
  lazy val shareCardGalleryController = new controllers.ShareCardGalleryController(controllerComponents, environmentMode,
    debugReadModels, new controllers.ShareCardFiles(processConfiguration.shareCardDirectory), urls = siteUrls)
  // The one /debug endpoint that runs in prod: admin-gated, it reloads the read-model caches.
  lazy val rehydrateController = new RehydrateController(controllerComponents, cityRequests, webReadModel, adminAction)
  // Dev-only SSE feed for the /debug live view; watches the SELECTED country's
  // `movies` via the same per-country stacks the /debug page
  // renders from. The live row's details cell ships empty (lazily fetched on
  // expand), so no cinema-URL snapshot is needed.
  lazy val debugStreamController = new DebugStreamController(controllerComponents, debugCountries, environmentMode, clock, urls = siteUrls)(using materializer)

  // Every country's identity staging (/debug/identity/staging): what each country's worker publishes to its own
  // database's `identity_staging`, read through the same per-country mirror connections the /debug stacks use.
  lazy val identityStagingController = new controllers.IdentityStagingController(controllerComponents, environmentMode,
    debugStores(conn => services.identity.staging.IdentityStaging.in(conn.database)),
    country, clock, urls = siteUrls)

  /** The controllers the router serves the /debug routes with ([[modules.AppComponents.router]]). */
  lazy val debugRouted = (debugController, cadenceController, debugReadModelController, tuneController, shareCardGalleryController,
    rehydrateController, identityStagingController, debugStreamController)
}
