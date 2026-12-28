package services

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.util.{Failure, Success, Try}

import models.Country
import org.mongodb.scala.{MongoClient, MongoDatabase, SingleObservableFuture}
import play.api.Logging
import settings.MongoConnectionSettings
import tools.MongoWriteErrors

/**
 * Single Mongo connection shared across every repository. Prior to this,
 * each `Mongo*Repository` built its own `MongoClient` in its lazy init — Movies +
 * Users + UserStates added up to three independent connection pools, three
 * Netty event loops, three replica-set monitor threads, and three Mongo
 * driver memory footprints on the same Atlas cluster. That tipped the JVM
 * RSS past the 512 MB Fly cgroup ceiling (the OOM-restart cycle
 * `b03hleb3x` chased down — bisected to `65c9368` Phase A, which added the
 * second + third clients).
 *
 * Standard Mongo driver usage is one `MongoClient` per process. This class
 * is that single client; repos take its `database` as an
 * `Option[MongoDatabase]` constructor arg, apply their own codec registry
 * via `.withCodecRegistry(...)`, and `getCollection[T]` from the resulting
 * view. The underlying connection pool / IO threads / monitor threads are
 * shared.
 *
 * Config ([[MongoConnectionSettings]]: the uri, the database, the tuning) is passed in, not read from the
 * ambient environment — a composition root resolves the process's
 * [[settings.MongoAddress]] (`MONGODB_URI` / `MONGODB_DB`) once and hands it down. Keeping the class a pure
 * function of its inputs is what lets the boot-failure behaviour be tested
 * without poking at process env vars.
 *
 * `required` decides what an absent/unreachable Mongo means:
 *   - `false` (tests, or a local dev who opted out) — disable silently and
 *     degrade: `database` is `None`, pages render with no films, repos no-op.
 *   - `true`  (production + local dev by default) — throw at construction so
 *     the app refuses to start rather than serve a broken, film-less site.
 *
 * The mode → `required` mapping (plus the `MONGODB_OPTIONAL` local opt-out)
 * lives in `Wiring`; `MongoRequirement.of` is its pure core. A root resolves the settings: `MongoAddress.connectionFor`
 * (a country's database on the process's cluster), `MongoConnectionSettings.of` (a database named outright),
 * `settings.MongoMirror` (the local read-mirror), `ProcessConfiguration.toolMongoConnection` (a script's own); the
 * clients several connections share are `tools.MongoClients`'.
 *
 * `close()` is idempotent. Wiring constructs one of these and calls
 * `close()` in its shutdown hook; each repository's own `close()` becomes a
 * no-op when it borrowed the database from here.
 */
open class MongoConnection(
    settings: MongoConnectionSettings,
    required: MongoRequirement,
    // An externally-owned `MongoClient` to bind this database view to, SHARED
    // across several per-country connections on one cluster. When set we do NOT
    // build or `close()` a client — the owner (WorkerMain) does — so N countries
    // reuse ONE connection pool / Netty event loop / replica-set monitor thread
    // set instead of each spinning a full client (the RSS blow-up this class was
    // created to avoid). When `None` we build (and close) our own from the settings'
    // uri, the single-connection default every existing call site keeps.
    sharedClient: Option[MongoClient] = None,
    // Run against the database every time a connect attempt SUCCEEDS — at boot and on a
    // background reconnect alike — before the database is published through `database`.
    // A throw fails that attempt: a transient one is retried, anything else aborts a
    // required boot or, on a reconnect, leaves the connection degraded for good. This is
    // where a writer claims its database ([[DatabaseOwner.claimFor]]), so a process that
    // booted with Mongo unreachable cannot start writing, once it reconnects, into a
    // database another country owns. Reads never wait on it: until it passes, `database`
    // is `None`, exactly the degraded state an unreachable Mongo already means.
    onConnected: MongoDatabase => Unit = _ => (),
    // The pools the background reconnect's scheduler comes from: asked for only when a connection starts degraded, and shut by
    // `close()`. A spec hands in a stepped scheduler to decide when the retry runs and what spacing it asks for.
    threadPools: tools.ThreadPools = tools.ThreadPools.Unmanaged) extends DatabaseBinding with Logging {

  private val dbName = settings.databaseName

  private val connectionRequired = required == MongoRequirement.Required

  // Stops the background reconnect. Without it a closed connection keeps probing
  // — and could publish a live client into a connection its owner has already
  // torn down — plus every test that exercises the degraded path would leak a
  // retry thread for the rest of the JVM's life.
  // `closed` and the connection are ONE value, changed by compare-and-set, so a close and the reconnect's publish are
  // one step each — see `close()`.
  private final case class Conn(closed: Boolean, result: (Option[MongoClient], Option[MongoDatabase]))
  private def closed: Boolean = state.get().closed
  private def initResult: (Option[MongoClient], Option[MongoDatabase]) = state.get().result

  // Eager — connecting now (at construction) surfaces wiring / network
  // problems at boot rather than at the first request. `Wiring` touches
  // `database` at the top of `start()` so the chain fires before any
  // background worker tries to read or write. When `required`, a failure
  // here throws straight out of construction and aborts boot.
  // An atomic `state` because a `required` connection that found Mongo UNREACHABLE starts
  // degraded and swaps a live client in from the background retry (see
  // `retryInBackground`), read by request threads.
  // Declared before `state`: the boot's reconnect starts from the constructor body below it.
  /** The scheduler the background reconnect runs on, while there is one: shut by `close()`. */
  private val reconnecter = new java.util.concurrent.atomic.AtomicReference[Option[java.util.concurrent.ScheduledExecutorService]](None)

  private val attempting = new java.util.concurrent.atomic.AtomicReference[Option[Thread]](None)
  /** The boot's connect, made once by the constructing thread: its connection, and whether it failed only on reachability
   *  with a requirement that reconnects such a connection in the background. */
  private val boot  = init()
  private val state = new java.util.concurrent.atomic.AtomicReference(Conn(closed = false, boot.result))

  // A connection that found Mongo unreachable at boot is the degraded one (a required one's every other
  // failure threw): reconnect in the background. Started only HERE, once `initResult` is assigned — the
  // reconnect loop reads it straight away, and started from inside `init` it could read the unassigned
  // field, die on an NPE, and leave the connection degraded for good.
  if boot.unreachable then settings.connectionString.foreach(retryInBackground)

  /** A required (or wanted) connection that found Mongo unreachable at boot: every repository wired from
   *  [[database]] then holds `None` for good — see [[DatabaseBinding]]. */
  val boundDegraded: Boolean = boot.unreachable

  /** The reconnect published a database nothing wired at boot will read: restart to use it. */
  def restartRequired: Boolean = boundDegraded && initResult._2.isDefined

  /** The shared `MongoDatabase` view — pre-bound to `dbName`. Repos
   *  `.withCodecRegistry(...)` it. `None` only when `required` is false and
   *  Mongo was absent/unreachable, or while a `required` one is degraded. */
  def database: Option[MongoDatabase] = initResult._2

  // Only close a client WE built. A `sharedClient` is owned by the caller
  // (WorkerMain closes it once, after every borrowing connection is stopped).
  //
  // One step with the reconnect's publish: `closed` and `initResult` are two
  // fields, and a close landing between the reconnect's check of the one and its write of the
  // other found no client to close, while the reconnect published one nobody would close.
  def close(): Unit = {
    val built = state.updateAndGet(conn => conn.copy(closed = true)).result._1
    if sharedClient.isEmpty then built.foreach(_.close())
    reconnecter.getAndSet(None).foreach { scheduler =>
      scheduler.shutdownNow()
      // Not from the attempt's own thread (the owner closing mid-probe, `onConnected`): it would wait for itself.
      if !attempting.get.exists(_ eq Thread.currentThread) &&
          !scheduler.awaitTermination(MongoConnection.ReconnectStopWait.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) then
        logger.warn(s"MongoConnection to $dbName: a reconnect still running ${MongoConnection.ReconnectStopWait} after close — " +
          "moving on; it publishes nothing into a closed connection.")
    }
  }

  /** One connect attempt: build (or borrow) the client and PROBE it. Shared by the
   *  boot path and the background retry so both mean exactly the same thing by
   *  "connected" — a probe that actually round-tripped, not a constructed client. */
  private def connect(connectionString: String): Try[(MongoClient, MongoDatabase)] = Try {
    val client = sharedClient.getOrElse(MongoClient(settings.clientSettings(connectionString)))
    val db     = client.getDatabase(dbName)
    MongoWriteErrors.opened(dbName)
    // Touch the database to surface connectivity errors at boot
    // (same `countDocuments`-against-a-known-collection probe the
    // old per-repository init used). Picking `movies` here because it
    // exists in every environment; an empty collection still
    // round-trips fine. The wait is the settings' probe timeout (default 30s) rather
    // than the old hard-coded 10s — see `DefaultProbeTimeout`.
    tools.AnyThrowable.rethrownAfter {
      val _ = Await.result(db.getCollection("movies").countDocuments().toFuture(), settings.probeWait) // the probe: only that it round-trips
      onConnected(db)
    } { e => MongoWriteErrors.observeRead(dbName, e); if sharedClient.isEmpty then client.close() }
    logger.info(s"MongoConnection connected to $dbName")
    (client, db)
  }

  /** Keep trying to reach an UNREACHABLE-at-boot Mongo, and publish the connection
   *  once it answers. Daemon thread so it never holds shutdown open. The backoff
   *  matters as much as the retry: a tight loop of connect probes from every web
   *  machine is the same stampede that kept the cluster down, so back off to a
   *  minute and stay there. Only reached for a required or wanted connection that was
   *  unreachable — an optional one that failed stays disabled, as before. */
  private def retryInBackground(connectionString: String): Unit = {
    val scheduler = threadPools.scheduler(s"mongo-reconnect-$dbName")
    reconnecter.set(Some(scheduler))
    scheduleAttempt(scheduler, connectionString, MongoConnection.FirstReconnectWait)
  }

  /** One attempt, `waitSeconds` from now (the wait doubled each time, up to a minute), until a database is published, the connection
   *  is closed, or the database is refused for good. A scheduler `close()` shut refuses the schedule: the loop ends. */
  private def scheduleAttempt(scheduler: java.util.concurrent.ScheduledExecutorService, connectionString: String, waitSeconds: Long): Unit =
    try {
      scheduler.schedule((() => attempt(scheduler, connectionString, waitSeconds)): Runnable, waitSeconds, java.util.concurrent.TimeUnit.SECONDS)
      ()
    } catch { case _: java.util.concurrent.RejectedExecutionException => () }

  private def attempt(scheduler: java.util.concurrent.ScheduledExecutorService, connectionString: String, waitSeconds: Long): Unit =
    if !closed && initResult._2.isEmpty then {
      attempting.set(Some(Thread.currentThread))
      val next = try reconnectAttempt(connectionString, waitSeconds) catch {
        case scala.util.control.NonFatal(e) =>
          logger.error(s"MongoConnection to $dbName: the reconnect attempt failed unexpectedly (${e.getMessage}) — retrying.")
          Some(MongoConnection.LongestReconnectWait)
      } finally attempting.set(None)
      next.foreach(scheduleAttempt(scheduler, connectionString, _))
    }

  /** One reconnect attempt after waiting `waitSeconds`: the next wait when Mongo is still unreachable, or `None`
   *  when the attempt settled it -- published, or refused for good. */
  private def reconnectAttempt(connectionString: String, waitSeconds: Long): Option[Long] =
    connect(connectionString) match {
      case Success((client, db)) =>
        publish(client, db)
        None
      case Failure(exception: DatabaseOwnershipConflict) =>
        // Reachable, but refused for good — the `onConnected` claim found another
        // country's database. Stay degraded: publishing it would let writes through.
        // Only that: any other failure (an auth error mid role change, a command error)
        // is retried, as before the claim existed — giving up left the process
        // degraded until something restarted it.
        logger.error(s"MongoConnection to $dbName reconnected but was REFUSED (${exception.getMessage}) — " +
          "staying degraded, nothing will be read from or written to it.")
        None
      case Failure(exception) =>
        val next = math.min(waitSeconds * 2, MongoConnection.LongestReconnectWait)
        logger.warn(s"MongoConnection to $dbName still unreachable (${exception.getMessage}) — " +
          s"retrying in ${next}s.")
        Some(next)
    }

  /** Publish a reconnected client -- unless `close()` landed while the probe was in flight: publishing then would
   *  hand the owner a client it will never close, so it is closed here instead. One step with `close()` — see there. */
  private def publish(client: MongoClient, db: MongoDatabase): Unit = {
    val published = !state.updateAndGet(conn => if conn.closed then conn else Conn(closed = false, (Some(client), Some(db)))).closed
    if published then logger.warn(s"MongoConnection to $dbName RECOVERED — but every repository wired at boot " +
      "holds no database; the process reports itself unhealthy so it is restarted onto it.")
    else if sharedClient.isEmpty then client.close()
  }

  private def init(): MongoConnection.Boot =
    settings.connectionString match {
      case None =>
        if connectionRequired then
          throw new IllegalStateException(
            "MONGODB_URI is not set but a Mongo connection is required — refusing to start.")
        logger.info("MONGODB_URI not set — MongoConnection disabled.")
        MongoConnection.Boot((None, None), unreachable = false)
      case Some(connectionString) =>
        connect(connectionString) match {
          case Success((client, db)) => MongoConnection.Boot((Some(client), Some(db)), unreachable = false)
          case Failure(exception)    => unconnected(connectionString, exception)
        }
    }

  /** The boot's connect attempt failed with `exception`.
   *
   *  A REACHABILITY failure must not abort boot, even when `required`. Refusing
   *  to start means Play never binds port 9000, so Fly's health check can never
   *  pass and the machine crash-loops — and every restart re-runs the boot
   *  hydrates, keeping an already-overloaded cluster too busy to recover. That
   *  is exactly how a slow Mongo became a total outage on 2026-07-18. Start
   *  degraded instead (`database` None → repos no-op, pages render film-less),
   *  let the health check pass, and reconnect in the background once the
   *  cluster answers — and, once it does, report not-alive (`restartRequired`) so the
   *  probe restarts the process: the repositories wired now keep their `None` for good
   *  (see DatabaseBinding). A MISCONFIGURATION still aborts: nothing about a bad URI
   *  or bad credentials fixes itself, so failing loudly at boot is right. */
  private def unconnected(connectionString: String, exception: Throwable): MongoConnection.Boot = {
    val hint      = MongoConnection.localUriHint(connectionString)
    val transient = MongoConnection.isTransient(exception)
    if connectionRequired && !transient then
      throw new IllegalStateException(
        s"MongoConnection init failed and a Mongo connection is required — refusing to start: ${exception.getMessage}$hint",
        exception)
    val unreachable = transient && required != MongoRequirement.Optional
    if unreachable then
      logger.error(s"MongoConnection to $dbName is UNREACHABLE (${exception.getMessage}) — " +
        s"starting DEGRADED rather than crash-looping; retrying in the background.$hint")
    else
      logger.error(s"MongoConnection init failed (${exception.getMessage}) — disabled.$hint")
    MongoConnection.Boot((None, None), unreachable)
  }
}

object MongoConnection {
  /** The boot's connect attempt: the connection it made (none when it failed), and whether it failed only on reachability
   *  with a requirement that reconnects in the background. */
  private final case class Boot(result: (Option[MongoClient], Option[MongoDatabase]), unreachable: Boolean)

  /** What a failed connect to a LOCAL URI adds to its log line: how to reach prod, which is never local. */
  private def localUriHint(connectionString: String): String =
    if connectionString.contains("127.0.0.1") || connectionString.contains("localhost") then
      " (local URI — for prod, launch under `scripts/with-prod-mongo.sh`, which opens the ssh tunnel to mongo-1)"
    else ""

  /** The reconnect's first wait, and the longest it backs off to, in seconds. */
  val FirstReconnectWait: Long   = 5L
  val LongestReconnectWait: Long = 60L

  /** How long `close()` waits for an attempt in flight to end once its scheduler is shut. */
  private val ReconnectStopWait = 2.seconds

  /** Is this init failure worth waiting out? Pure classifier, and the other half of
   *  the boot-failure decision alongside [[MongoRequirement.of]].
   *
   *  TRANSIENT — the cluster is there but did not answer in time (server selection
   *  timed out, a socket timed out, the connection dropped). Retrying fixes it, so
   *  a `required` connection starts DEGRADED rather than aborting boot: a process
   *  that refuses to start never binds its port, never passes a health check, and
   *  crash-loops — re-running its boot hydrates each time and keeping an
   *  overloaded cluster from recovering (the 2026-07-18 outage).
   *
   *  PERMANENT — everything else: a malformed connection string, bad credentials,
   *  an unknown database. No amount of retrying helps, so failing loudly at boot
   *  is the honest signal and the existing behaviour is kept.
   *
   *  Deliberately matched on the driver's TIMEOUT/SOCKET family rather than on
   *  message text, which changes between driver versions. `MongoSecurityException`
   *  is checked FIRST because it extends `MongoException` and can wrap an
   *  `IOException` — an auth failure must never read as transient. */
  def isTransient(exception: Throwable): Boolean = exception match {
    case _: com.mongodb.MongoSecurityException      => false
    case _: com.mongodb.MongoTimeoutException       => true
    case _: com.mongodb.MongoSocketException        => true
    case _: com.mongodb.MongoNotPrimaryException    => true
    case _: com.mongodb.MongoNodeIsRecoveringException => true
    case _: java.util.concurrent.TimeoutException   => true
    case _                                          => false
  }

  /** A connection WRITING `country`'s corpus — the worker and every `worker/Test/runMain scripts.*` tool that writes —
   *  claimed for that country through [[DatabaseOwner]] before the caller can write anything. What the claim adds is
   *  that settings naming ANOTHER country's database (`.env.local`'s `kinowo` under a German run — how DE/UK rows
   *  reached the Polish corpus) are refused with an `IllegalStateException` instead of written into. The claim runs on
   *  every successful connect, including a background reconnect after an unreachable boot. */
  def forCountry(settings: MongoConnectionSettings, required: MongoRequirement, country: Country,
      sharedClient: Option[MongoClient]): MongoConnection =
    new MongoConnection(settings, required, sharedClient, onConnected = DatabaseOwner.claimFor(country))
}
