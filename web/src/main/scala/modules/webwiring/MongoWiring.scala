package modules.webwiring

import play.api.Mode
import services.MongoConnection
import services.MongoRequirement
import settings.MongoTuning

/** ── Mongo ─────────────────────────────────────────────────────────────────
 *  The one `MongoClient` this process opens, and the two database views on it:
 *  this country's corpus, the shared users database and the fleet database. */
trait MongoWiring { self: Wiring =>

  // A missing/unreachable Mongo is a hard boot failure everywhere except tests
  // (opt back into silent-degrade with MONGODB_OPTIONAL=true) — see
  // `MongoConnection`.
  protected lazy val mongoRequired: MongoRequirement = {
    MongoRequirement.of(environmentMode match {
      case Mode.Test => settings.ApplicationMode.Test
      case Mode.Dev  => settings.ApplicationMode.Development
      case Mode.Prod => settings.ApplicationMode.Production
    }, processConfiguration.mongoOptional)
  }

  // ONE MongoClient behind every database view this process opens — this
  // country's corpus, and the shared users database below when that is a
  // different one. Built here, once, so the second view BORROWS this pool: a
  // client per view is a second connection pool, Netty event loop and
  // replica-set monitor thread set, which is the RSS
  // blow-up `MongoConnection` was written to avoid. `None` when the address names
  // no cluster — then there is no pool to share and each connection degrades on its
  // own, exactly as before. Owned by the root: `stop()` closes it after the
  // connections that borrowed it, since their own close() deliberately leaves it
  // alone.
  protected lazy val mongoSharedClient: Option[org.mongodb.scala.MongoClient] = {
    val _ = mongoWriteErrors // forced first: its series counts the shared client's writes
    mongoAddress.clientSettings(mongoTuning).map(tools.MongoClients.shared)
  }

  lazy val mongoConnection: MongoConnection =
    new MongoConnection(mongoAddress.connectionFor(country, mongoTuning), mongoRequired, sharedClient = mongoSharedClient)

  /** Where every store of this process counts a failed write or a refused grant ([[tools.MongoWriteErrors]]), on the
   *  tier's one registry, adopted before the client exists. */
  protected lazy val mongoWriteErrors: tools.MongoWriteErrors.Series = {
    val series = tools.MongoWriteErrors.Series.web(webJvmMetrics.registry)
    adoptMongoWriteErrors(series)
    series
  }

  /** Make `series` the PROCESS's Mongo write-error sink ([[tools.MongoWriteErrors.bind]]) -- the production root's
   *  call alone. A test wiring shares its JVM with every other spec running in parallel, and binding the process's
   *  sink would count their stores into its registry (`deploy.WebMetricsAtBootSpec`, "a test wiring"). */
  protected def adoptMongoWriteErrors(series: tools.MongoWriteErrors.Series): Unit

  /** How every connection this deployment opens dials (`MONGODB_PROBE_TIMEOUT_SECONDS`,
   *  `KINOWO_MONGO_MAX_POOL_SIZE`). */
  protected lazy val mongoTuning: MongoTuning = MongoTuning.from(processConfiguration, settings.ProcessTier.Web)

  // ── Users ─────────────────────────────────────────────────────────────────
  // `users` + `userStates` come off `UsersDatabase.name` rather than this
  // deployment's own database, so ONE account follows a visitor across every
  // country instead of one unrelated account per country wearing the same email. That
  // matters most where the session cookie now DOES travel: the four Showtimes
  // countries share one origin, so a `userId` minted under /uk arrives at /de,
  // and against a per-country database it would resolve to nobody — a silent
  // sign-out with the visitor's hidden films apparently gone.
  // Unset (`MONGODB_USERS_DB`), this IS this deployment's database and one
  // connection object serves both — no second boot probe of a database we are
  // already talking to.
  lazy val usersConnection: MongoConnection = Wiring.connectionTo(
    ownDbName    = mongoAddress.databaseFor(country),
    sharedDbName = settings.UsersDatabase.name(processConfiguration.usersDatabase, mongoAddress.databaseFor(country)),
    own          = mongoConnection,
    openShared   = database => new MongoConnection(settings.MongoConnectionSettings.of(mongoAddress.uri, database, mongoTuning), mongoRequired, sharedClient = mongoSharedClient))

  // ── Fleet ─────────────────────────────────────────────────────────────────
  // The database every country's deployment shares with the workers (`services.FleetDatabase`):
  // the web writes the film pages Facebook's crawler fetched there, and holds the workers'
  // re-scrapes when a Facebook sign-in reads the app's allowance nearly spent. Optional:
  // unreachable or refused, it is only those that stop.
  lazy val fleetConnection: MongoConnection = Wiring.connectionTo(
    ownDbName    = mongoAddress.databaseFor(country),
    sharedDbName = services.FleetDatabase.name(processConfiguration.fleetDatabase),
    own          = mongoConnection,
    openShared   = database => new MongoConnection(settings.MongoConnectionSettings.of(mongoAddress.uri, database, mongoTuning), services.MongoRequirement.Optional, sharedClient = mongoSharedClient))
}
