package modules

import scala.util.Using
import java.net.InetSocketAddress
import java.util.concurrent.CountDownLatch

import scala.util.control.NonFatal

import com.sun.net.httpserver.HttpServer
import models.Country
import modules.wiring.BootSteps
import modules.wiring.WorkerWiring
import org.mongodb.scala.MongoClient
import play.api.Logging
import settings.MongoTuning
import settings.{HealthPort, HeapDumpDirectory, ProcessConfiguration}
import tools.{AnyThrowable, ExecutionBudget, IssuerCertificateFetching, ProxyTunnelAuthentication}

/**
 * Entry point for the scrape/enrich worker. A plain `def main` (not `extends
 * App`) so the body runs on an initialised JVM rather than in static-init — a
 * Mongo timeout or a Sentry-via-logback page during boot then surfaces as an
 * ordinary stack trace + non-zero exit (which Fly restarts), not an
 * `ExceptionInInitializerError`.
 *
 * The only inbound HTTP is a Fly health check, served by the JDK's built-in
 * HttpServer — no Play server, router, or Twirl. The main thread parks on a
 * latch so the JVM stays up; a SIGTERM (Fly machine stop) runs the drain hook.
 */
object WorkerMain extends Logging {

  def main(args: Array[String]): Unit = {
    val process = configureProcess()

    // Bring up /health BEFORE the scrape+enrich boot. The first full scrape +
    // cache hydrate can take ~a minute; liveness ("the process is up") must not
    // wait on readiness ("warmed up"), or Fly's health check times out within
    // its grace period and the deploy fails on a machine that's actually fine.
    // If anything after this throws (e.g. Mongo unreachable, a malformed
    // MONGODB_URI) we stop /health and exit non-zero so the failure still
    // surfaces as a crash-loop rather than a healthy-but-idle worker.
    // The process's one monotonic clock for what it times before (and beside) the wirings, which keep their own.
    val stopwatch = tools.Stopwatch.System
    val port      = process.healthPort(HealthPort(9000)).value
    val liveness  = new BootLiveness
    val readiness = new BootReadiness(WorkerMain.ReadinessCap, stopwatch)
    val health    = startHealthServer(port, liveness, readiness)
    logger.info(s"Worker health up on :$port/health — booting scrape/enrich…")

    val done = new CountDownLatch(1)
    bootedOrExited(health) {
      val countries = bootableCountries(process, health)
      val shared    = SharedResources.build(process, countries, stopwatch)
      val wirings   = startWirings(process, countries, shared, health)
      // Registered as soon as the countries run, so an exit on a failure below still drains them.
      // What the operator endpoints start below and the drain stops first: the /metrics refresh, which must not keep
      // rendering against wirings being stopped.
      val endpointStops = new java.util.concurrent.ConcurrentLinkedQueue[() => Unit]()
      // A JVM shutdown hook is a Thread by the JDK's contract.
      Runtime.getRuntime.addShutdownHook(Thread.ofPlatform().unstarted(() => shutDown(shared, wirings, health, endpointStops, done)))
      // /health is a property of the MACHINE, not of any one country, so it folds
      // across every wiring — see [[WorkerFleet]]. Metrics likewise cover all countries
      // (shared registry, `country` label).
      val fleet = new WorkerFleet(wirings.map(_.livenessWatchdog), wirings.flatMap(_.databaseBindings))
      logger.info("Worker up — scraping/enriching")
      readiness.becomes(() => wirings.forall(_.bootSettled))
      // Process-wide config (KINOWO_HEAP_DUMP_DIR), so it reads the same on every
      // wiring — one dump dir per machine, not per country.
      val primary = wirings.headOption.getOrElse(throw new IllegalStateException("no country booted"))
      endpointStops.add(addOperatorEndpoints(health, port, shared.metrics, wirings, primary))

      // Now that the heartbeat + watchdog are running, let /health report real
      // liveness: it goes 503 (and the watchdog restarts the process) only once a
      // heartbeat pulse has been stale for minutes — a wedged JVM, not a slow boot.
      // ANY country going stale wedges the machine they share.
      liveness.becomes(() => fleet.isAlive)
      ensureHeapDumpDirectory(primary.heapDumpDirectory)
    }
    done.await()
  }

  /** `boot`'s answer or, on ANY failure (a fatal one included: a LinkageError off a stale class, an
   *  OutOfMemoryError), `cleanUp` run, /health stopped and the process exited non-zero. Let through, a
   *  failure would end the main thread and leave the process up (the health server's dispatcher is no
   *  daemon), /health answering alive, with no country running. */
  private[modules] def bootedOrExited[A](health: HttpServer, cleanUp: () => Unit = () => (),
                                         exit: Int => Nothing = code => sys.exit(code))(boot: => A): A =
    AnyThrowable.captured(boot) match {
      case Right(answer) => answer
      case Left(e) =>
        logger.error(s"Worker failed to start — shutting down: ${e.getMessage}", e)
        try cleanUp() catch { case NonFatal(cleanUpFailure) => logger.warn(s"Boot clean-up failed: ${cleanUpFailure.getMessage}") }
        health.stop(0)
        exit(1)
    }

  /** The JVM-wide settings and the process's configuration, before anything else runs. FIRST, before anything
   *  touches java.net.http: the residential egress tunnels HTTPS through an authenticated proxy, which the JDK's
   *  default refuses — see ProxyTunnelAuthentication for why this is the process's to set, once. Likewise the AIA
   *  intermediate fetching some cinema hosts' broken chains need (IssuerCertificateFetching). Then the process's
   *  config and the typed values resolved from it, HERE, once — the only place in the worker that asks the process
   *  anything; every wiring is handed them. */
  private def configureProcess(): ProcessConfiguration = {
    ProxyTunnelAuthentication.BasicAllowed.applyToJvm()
    IssuerCertificateFetching.Enabled.applyToJvm()
    val process = ProcessConfiguration.resolve()
    // Before the first line: every line from here on names the image it came from (`build`), what ties it to a deploy.
    tools.LogFields.stampBuild(process.commit.value)
    logger.info(s"Worker starting — commit ${process.commit.value}")
    process
  }

  /** Ensure the heap-dump volume dir exists so the JVM's HeapDumpOnOutOfMemoryError (hard-OOM path) and the
   *  watchdog (death-spiral path) both have somewhere to write. */
  private[modules] def ensureHeapDumpDirectory(heapDumpDir: HeapDumpDirectory): Unit =
    try { val _ = java.nio.file.Files.createDirectories(heapDumpDir.value) }
    catch { case NonFatal(e) => logger.warn(s"Could not create heap-dump dir ${heapDumpDir.value}: ${e.getMessage}") }

  /** The countries this worker runs (KINOWO_COUNTRIES, default just the default country), unknown codes
   *  warned and skipped. A configuration this process cannot normalise correctly is refused, before any
   *  wiring touches the corpus: /health stopped and the process exited. */
  private[modules] def bootableCountries(process: ProcessConfiguration, health: HttpServer,
                                         exit: Int => Nothing = code => sys.exit(code)): Seq[Country] = {
    val countries = process.workerCountries.value
    process.unknownCountryCodes.foreach(code => logger.warn(s"Unknown country code '${code.value}' in KINOWO_COUNTRIES — skipping."))
    unsupportedCountries(countries).foreach[Unit] { why =>
      logger.error(why)
      health.stop(0)
      exit(1)
    }
    countries
  }

  /** What every country's wiring shares, built ONCE per process: one background concurrency budget and
   *  one MongoClient — so all countries draw run permits from one cap and reuse one connection pool /
   *  monitor-thread set, each still keeping its OWN event bus and per-country database view — one
   *  metrics bundle, one poster-shrink gate, and the process's config (env vars, -D properties, and,
   *  once each wiring's EnvConfigService starts, the admin overrides), so a flip reaches all of them. */
  private final case class SharedResources(
    boot:             BootSteps,
    budget:           ExecutionBudget,
    client:           Option[MongoClient],
    metrics:          modules.wiring.WorkerMetrics,
    posterShrinkGate: tools.PosterDecodeGate
  )

  private object SharedResources {
    def build(process: ProcessConfiguration, countries: Seq[Country], stopwatch: tools.Stopwatch): SharedResources = {
      // The process's own boot steps, timed like each country's (`BootSteps`): the first seconds
      // after JVM start went unaccounted — "Worker running countries" came ~6 s after start.
      val boot   = new BootSteps("process", stopwatch)
      val budget = boot.step("background budget")(WorkerWiring.backgroundBudgetFrom(process))
      val client = boot.step("mongo client")(process.mongoAddress.clientSettings(MongoTuning.from(process, settings.ProcessTier.Worker)).map(tools.MongoClients.shared))
      // ONE metrics bundle for the whole JVM: a single Prometheus registry + one set
      // of metric objects (each tagged with a `country` label), shared by every
      // country's wiring. This is what fixes the earlier "primary country's registry
      // only, others headless" gap — every country writes its own `country="…"` slice
      // and ALL of them surface on the single /metrics endpoint.
      val metrics = boot.step("metrics bundle")(new modules.wiring.WorkerMetrics(
        countries.map(_.code), process.workerPoolSize(modules.wiring.TaskQueueWiring.DefaultWorkerPoolSize),
        // The process-wide bundle outlives every country's wiring; its own stop() shuts its sampler.
        tools.ThreadPools.Unmanaged))
      // Every country's stores report their failed writes and refused grants here: one client, one count.
      tools.MongoWriteErrors.bind(metrics.mongoWriteErrors)
      // ONE poster-shrink gate for the JVM: the vips child it bounds shares the pod's
      // memory cgroup with every country's renders.
      val gate = boot.step("poster shrink gate")(services.sharecards.VipsPosterShrinker.newGate())
      logger.info(s"Worker running countries: ${countries.map(_.code).mkString(", ")}")
      SharedResources(boot, budget, client, metrics, gate)
    }
  }

  /** Build and start every country's wiring. A failure closes the shared client, stops /health and exits
   *  non-zero ([[bootedOrExited]]). */
  private def startWirings(process: ProcessConfiguration, countries: Seq[Country], shared: SharedResources,
                           health: HttpServer): Seq[WorkerWiring] =
    bootedOrExited(health, cleanUp = () => shared.client.foreach(_.close())) {
      val boot = shared.boot
      val ws = boot.step("build wirings")(countries.map(c =>
        new WorkerWiring(c, shared.budget, shared.client, Some(shared.metrics), shared.posterShrinkGate, process.env)))
      // Open (and so claim — `MongoConnection.forCountry`) every country's database
      // before any wiring starts, so a mismatch refuses the whole boot up front.
      boot.step("claim databases")(ws.foreach(_.mongoConnection))
      boot.step("start countries")(ws.foreach(_.start()))
      boot.step("jvm samplers")(shared.metrics.start()) // process-level JVM/native samplers, once
      logger.info(boot.summary)
      // Process-wide secrets, so reported once rather than per country: gauge + WARN for
      // any integration a missing one has quietly switched off.
      val integrations = modules.wiring.WorkerIntegrations.features(process)
      shared.metrics.envGatedFeatures.recordIntegrations(integrations)
      services.metrics.worker.EnvGatedFeature.disabledWarning("integration", integrations).foreach(w => logger.warn(w))
      ws
    }

  /** /metrics — registered now that every country's queue + metrics are live: one scrape renders the
   *  shared registry with all countries' series — and the on-demand /heapdump and /profile. What stops /metrics'
   *  refresh. */
  private def addOperatorEndpoints(health: HttpServer, port: Int, metrics: modules.wiring.WorkerMetrics,
                                   wirings: Seq[WorkerWiring], primary: WorkerWiring): () => Unit = {
    val stopMetrics = addMetricsEndpoint(health, metrics, wirings, primary)
    logger.info(s"Worker metrics up on :$port/metrics")
    addHeapDumpEndpoint(health, primary.heapDumpDirectory, (directory, reason) => tools.HeapDumper.dump(directory.value, reason, primary.clock))
    addProfileEndpoint(health, new JfrFlightRecorder(primary.heapDumpDirectory, clock = primary.clock))
    stopMetrics
  }

  /** The drain's steps in order, each failure logged and the drain going on, whatever a step threw -- a fatal error
   *  included: the process is ending either way, and each later step still owes its own resources' release. An
   *  interrupted step's flag (`AnyThrowable.captured` keeps it) is cleared before the next step, which would otherwise
   *  fail at its first wait, and set again on this thread once the drain ends. */
  private[modules] def drain(steps: Seq[(String, () => Unit)]): Unit = {
    val interrupted = steps.foldLeft(Thread.interrupted()) { case (interruptedSoFar, (what, step)) =>
      AnyThrowable.captured(step()).left.foreach(e => logger.warn(s"$what error on shutdown: ${e.getMessage}"))
      Thread.interrupted() || interruptedSoFar
    }
    if interrupted then Thread.currentThread().interrupt()
  }

  /** The SIGTERM drain: the process samplers, then each wiring, then the shared client — last, since each
   *  wiring's `stop()` closed only its own (per-country) resources; the borrowed client is owned here. */
  private def shutDown(shared: SharedResources, wirings: Seq[WorkerWiring], health: HttpServer,
                       endpointStops: java.util.Collection[() => Unit], done: CountDownLatch): Unit = {
    logger.info("Worker received shutdown signal — draining the enrichment cascade…")
    import scala.jdk.CollectionConverters.*
    drain(
      (endpointStops.asScala.toSeq.map(stop => "Metrics refresh stop" -> stop) :+
        ("Metrics stop" -> (() => shared.metrics.stop()))) ++ // process-level samplers, once
        wirings.map(w => "Drain" -> (() => w.stop())) :+
        ("Mongo client close" -> (() => shared.client.foreach(_.close()))))
    health.stop(0)
    health.getExecutor match {                               // the server leaves its own pool to whoever made it
      case pool: java.util.concurrent.ExecutorService => pool.shutdownNow(); ()
      case _                                          => ()
    }
    done.countDown()
  }

  /** Why this worker must NOT boot with the countries it was given, or None when
   *  the configuration is safe.
   *
   *  Introduced because the title normalizer used to resolve ONE rule set per
   *  process from the environment, so a multi-country worker keyed every country
   *  with Poland's rules — the German "Minions & Monster" stored as
   *  `minionsimonster`, a key its own web tier could never produce. That cause is
   *  gone: every component now takes its country's normalizer from its wiring
   *  (`CorpusWiring.titleNormalizer`), and `NoDefaultTitleNormalizerSpec` keeps an
   *  environment-resolved default from coming back. The refusal stays until
   *  running several countries in one JVM is a deliberate deploy decision. */
  private[modules] def unsupportedCountries(countries: Seq[Country]): Option[String] =
    Option.when(countries.sizeIs > 1)(
      s"KINOWO_COUNTRIES names ${countries.size} countries (${countries.map(_.code).mkString(", ")}), but a " +
        s"worker runs one country per process: give each country its own worker.")

  private def startHealthServer(port: Int, liveness: BootLiveness, readiness: BootReadiness): HttpServer = {
    val server = HttpServer.create(new InetSocketAddress("0.0.0.0", port), 0)
    addHealthEndpoint(server, liveness)
    addReadyEndpoint(server, readiness)
    // A tiny daemon pool (not the default single caller-runs executor) so a
    // /metrics scrape — which reads the queue depth from Mongo and can block up
    // to its Await timeout if Mongo is slow — can't delay the /health check.
    // At most a few dozen requests wait; past that the server's own dispatcher answers them.
    server.setExecutor(tools.DaemonExecutors.boundedPool("worker-http", threads = 2, queueCapacity = 64, tools.WhenFull.RunOnCaller))
    server.start()
    server
  }

  private def respond(exchange: com.sun.net.httpserver.HttpExchange, status: Int, text: String): Unit =
    respond(exchange, status, text.getBytes("UTF-8"))

  /** Answer `exchange` with `status` and `body`, closing the response. */
  private def respond(exchange: com.sun.net.httpserver.HttpExchange, status: Int, body: Array[Byte]): Unit = {
    exchange.sendResponseHeaders(status, body.length.toLong)
    Using.resource(exchange.getResponseBody)(_.write(body))
  }

  /** `/health`: 200 while `liveness` holds, 503 once it doesn't. */
  private[modules] def addHealthEndpoint(server: HttpServer, liveness: BootLiveness): Unit = {
    server.createContext("/health", exchange => {
      val alive = liveness.isAlive
      respond(exchange, if alive then 200 else 503, if alive then "ok" else "wedged")
    })
    ()
  }

  /** `/ready`: 200 once the boot work has settled (see [[BootReadiness]]), 503 while it runs. */
  private[modules] def addReadyEndpoint(server: HttpServer, readiness: BootReadiness): Unit = {
    server.createContext("/ready", exchange => {
      val ready = readiness.isReady
      respond(exchange, if ready then 200 else 503, if ready then "ready" else "booting")
    })
    ()
  }

  /** On-demand HPROF dump of the LIVE heap, written to the Fly volume.
   *
   *  `-XX:+HeapDumpOnOutOfMemoryError` only fires at the hard OOM, which is exactly
   *  when you have already lost the machine — and a worker that is merely running hot
   *  never produces one at all. That left the only way to inspect a suspicious heap
   *  being to wait for it to die. The box is JRE-only (no jcmd/jmap), so nothing can
   *  attach from outside either; [[tools.HeapDumper]] could already do this from
   *  inside the process, it just had no trigger but the wedged-watchdog.
   *
   *  Same exposure as /metrics: port 9000 is reachable on the cluster's
   *  private network (Prometheus scrapes it over a NodePort), never publicly.
   *
   *    kubectl -n kinowo port-forward deploy/worker-uk 9000:9000 &
   *    curl -X POST localhost:9000/heapdump
   *
   *  POST-only: a dump stops the world for the length of a full GC and writes a few
   *  hundred MB to the volume, so it must not be reachable by a stray GET from a
   *  health-checker or a link-prefetch. `dump` is injected so the endpoint is testable
   *  without dumping the test JVM's own heap. */
  private[modules] def addHeapDumpEndpoint(server: HttpServer, dir: HeapDumpDirectory,
                                           dump: (HeapDumpDirectory, tools.HeapDumper.Reason) => Option[String]): Unit = {
    server.createContext("/heapdump", exchange => {
      val (status, text) =
        if exchange.getRequestMethod != "POST" then (405, "POST to take a heap dump (it stops the world)")
        else dump(dir, tools.HeapDumper.Requested).fold((500, "heap dump failed — see the worker log"))(p => (200, s"wrote $p"))
      respond(exchange, status, text)
    })
    ()
  }

  /** `/profile?seconds=N`: record a Java Flight Recorder profile of the worker for N seconds
   *  (default 600, 60..1800) into the heap-dump directory, written when it ends. Same exposure and
   *  POST-only rule as `/heapdump`; a recording costs a percent or two of CPU while it runs.
   *
   *    curl -X POST 'localhost:9000/profile?seconds=600'
   */
  private[modules] def addProfileEndpoint(server: HttpServer, recorder: FlightRecorder): Unit = {
    server.createContext("/profile", exchange => {
      val seconds = Option(exchange.getRequestURI.getQuery).toSeq.flatMap(_.split('&'))
        .collectFirst { case q if q.startsWith("seconds=") => q.stripPrefix("seconds=").toIntOption }.flatten
      val (status, text) =
        if exchange.getRequestMethod != "POST" then (405, "POST to start a profile")
        else seconds.getOrElse(ProfileSeconds.default) match {
          case s if s < ProfileSeconds.min || s > ProfileSeconds.max =>
            (400, s"seconds must be ${ProfileSeconds.min}..${ProfileSeconds.max}")
          case s => recorder.record(scala.concurrent.duration.Duration(s.toLong, "seconds")).fold(
            refused => (409, refused), file => (202, s"recording $s s to $file"))
        }
      respond(exchange, status, text)
    })
    ()
  }

  private[modules] object ProfileSeconds {
    val default = 600
    val min     = 60
    val max     = 1800
  }

  private val MetricsActiveLimit = 1000

  /** How long `/ready` waits for the boot work at most: a US boot's slowest part, the identity
   *  take-up, settles in ~4–5 min on a contended node, so a step still running past twice that
   *  is stuck, and the next rollout should not wait on it. */
  val ReadinessCap: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.Duration(8, "minutes")

  /** Worker task-pipeline metrics for the VictoriaMetrics scrape (the `[[metrics]]`
   *  block in each worker overlay). Registered on the SAME HttpServer as /health, AFTER
   *  WorkerWiring is up since it reads the live queue + metrics. Served from a
   *  [[services.metrics.worker.MetricsSnapshotCache]] so the scrape never blocks on the
   *  Mongo reads taskMetrics.scrape performs — see that class for why. What stops its refresh. */
  private def addMetricsEndpoint(server: HttpServer, workerMetrics: modules.wiring.WorkerMetrics, wirings: Seq[WorkerWiring],
                                 primary: WorkerWiring): () => Unit = {
    // Render the exposition OFF the scrape request path. The per-country scrape
    // reads each country's queue depth + staging counts from Mongo (a find + three
    // countDocuments + a full staging scan, each a 10s Await); doing that inside the
    // handler made a momentarily-slow Mongo blow VictoriaMetrics' 10s scrape_timeout
    // → up=0 → every kinowo_worker_* panel blank for that window. The cache refreshes
    // on a daemon thread and the handler just returns the last rendered bytes.
    //
    // One render over the SHARED registry covers every country (each wiring supplies
    // its own country-tagged queue sample) plus the process-level JVM/native series.
    val clock    = primary.clock
    val snapshot = new services.metrics.worker.MetricsSnapshotCache(render = now =>
      workerMetrics.taskSeries.scrape(
        wirings.map(w => services.tasks.WorkerTaskMetrics.CountryQueueSample.read(
          w.country.code, w.taskQueue.monitor(MetricsActiveLimit),
          w.movieRepository.changeStreamLiveness)),
        now), clock = clock, scheduler = tools.DaemonExecutors.scheduler("worker-metrics-refresh"))
    snapshot.start()
    server.createContext("/metrics", exchange => {
      val body = snapshot.serve()
      if body.isEmpty then {
        exchange.sendResponseHeaders(503, -1) // only before the first refresh completes
        exchange.close()
      } else {
        exchange.getResponseHeaders.set("Content-Type", "text/plain; version=0.0.4; charset=utf-8")
        respond(exchange, 200, body)
      }
    })
    () => snapshot.stop()
  }
}
