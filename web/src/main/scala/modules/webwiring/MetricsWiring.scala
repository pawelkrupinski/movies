package modules.webwiring

import controllers.{MetricsController, WebMovieMetrics}
import services.metrics.web.{LegacyAddressMetrics, WebCacheMetrics, WebDecodeFailureMetrics, WebHostMetrics, WebHttpMetrics, WebJvmMetrics, WebRenderMetrics, WebRouteUsageMetrics}
import services.users.{UserStateIndexMetrics, UserStateWriteMetrics}
import java.io.File

/** ── /metrics ──────────────────────────────────────────────────────────────
 *  Everything the web tier exposes to Prometheus, on ONE registry: the served
 *  corpus, the JVM, request rate/latency, the host, the in-heap caches, and
 *  per-scraper-client fallback saturation. `filmwebFallbackStore` (below) is
 *  `AdminWiring`'s, reached through the shared `self: Wiring` self-type. */
trait MetricsWiring { self: Wiring =>

  // Exposes the in-app /uptime health (Mongo `uptimeBuckets`) as Prometheus
  // gauges for the self-hosted Grafana — host metrics alone can't see a service
  // failing silently behind a fallback (the residential proxy → direct case).
  // Samples per-city served-film counts every minute (all future / showing
  // tomorrow), appended to /metrics for Grafana to graph + alert on swings.
  // A web deployment serves exactly one country; tag its /metrics with that
  // country so its series line up with the worker's per-country series in Grafana.
  private def metricsCountry = country
  lazy val webMovieMetrics = managedResources.stopping(new WebMovieMetrics(movieControllerService, country, ticks = ticks, threadPools = threadPools))
  lazy val webJvmMetrics = WebJvmMetrics.registered()
  /** Where this tier's periodic loops report each completed run (`ScheduledTickStale`). */
  lazy val ticks: tools.TickRecorder =
    services.metrics.ScheduledTickMetrics.web(webJvmMetrics.registry).forCountry(metricsCountry.code, clock)
  // Request rate / error rate / latency, recorded by `HttpMetricsFilter` on the
  // SAME registry the JVM collectors use — so it surfaces on the existing
  // /metrics body with no new endpoint. Replaces the dead Fly-proxy panels
  // (`fly_app_http_*`); see WebHttpMetrics for the cardinality rules.
  lazy val webHttpMetrics = new WebHttpMetrics(webJvmMetrics.registry, metricsCountry.code)
  // When each route was last called, and by which kind of client — the
  // retirement signal for old endpoints. See WebRouteUsageMetrics.
  lazy val webRouteUsageMetrics = new WebRouteUsageMetrics(webJvmMetrics.registry, metricsCountry.code, clock)
  // Which old city addresses are still served, by kind and client: the signal for
  // dropping the old-owner table and the legacy redirects. See LegacyAddressMetrics.
  lazy val legacyAddressMetrics = new LegacyAddressMetrics(webJvmMetrics.registry, metricsCountry.code, clock)
  lazy val webRenderMetrics = new WebRenderMetrics(webJvmMetrics.registry, metricsCountry.code)
  // The MACHINE's free RAM and free disk, read from the process's own kernel.
  // Same registry again, same reason — and same cause: Fly's host metrics
  // (`fly_instance_memory_*`, `fly_volume_*`) died with the managed-Prometheus
  // token, and nothing else scrapes the web tier's host.
  // NOT lazy: nothing reads this object again — registering its callback gauges
  // on the registry IS its whole job — so a `lazy val` would never be forced and
  // the panels would stay as blank as they were with Fly's metrics gone.
  @scala.annotation.unused private val webHostMetrics = new WebHostMetrics(webJvmMetrics.registry, metricsCountry.code, diskRoot = new File("/"))
  // How much heap the gzipped-response cache is holding, against its budget. NOT
  // lazy for the same reason as the line above: registering the gauges is the
  // whole job. It forces `encodedResponseCache`, which is only a map — no I/O, no
  // ordering constraint.
  // Every in-heap cache this tier holds, on one `kinowo_web_cache_*` family.
  @scala.annotation.unused private val webCacheMetrics = new WebCacheMetrics(webJvmMetrics.registry, metricsCountry.code, Seq(
    "response" -> (() => encodedResponseCache.occupancy),
    "cards" -> (() => filmCards.occupancy)) ++
    // Only the production minifier memoises; dev mode's pass-through has nothing to report.
    (minifier match {
      case memoising: tools.MemoisingMinifier => Seq("minifier" -> (() => memoising.occupancy))
      case _                                  => Nil
    }))
  lazy val metricsController = new MetricsController(controllerComponents, uptimeMonitor, filmwebFallbackStore, webMovieMetrics, webJvmMetrics, metricsCountry.code, clock)
  // Every atomic user-state write, by endpoint and outcome — see the class doc.
  // Safe as `lazy`, unlike webHostMetrics/webCacheMetrics above: `userStateRepository`
  // (UsersWiring) holds it and is forced at boot through the router, so this gets
  // forced too — nothing here needs an eager `val`.
  lazy val userStateWriteMetrics = new UserStateWriteMetrics(webJvmMetrics.registry, metricsCountry.code)
  lazy val webDecodeFailureMetrics = new WebDecodeFailureMetrics(webJvmMetrics.registry, metricsCountry.code)
  // Whether `userStates` has its unique userId index — see the class doc. Lazy, as above.
  lazy val userStateIndexMetrics = new UserStateIndexMetrics(webJvmMetrics.registry, metricsCountry.code)

  /** Build every metric this tier publishes, and seed the router's `routes` (Play's documentation: method, generated
   *  path), before the first request: each family then carries its series from the first scrape, so an alert over
   *  one compares a value and an absent family is a fault (deploy.WebMetricsAtBootSpec). Without it the lazy vals
   *  above are built by their first user, which for some is the first request that touches them. Called once by
   *  `AppComponents`, as soon as its router exists. */
  def metricsAtBoot(routes: Seq[(String, String)]): Unit = {
    // Each registers its families as it is built; the values are not needed here.
    Seq[AnyRef](ticks, webHttpMetrics, webRouteUsageMetrics, legacyAddressMetrics, webRenderMetrics, userStateWriteMetrics,
      webDecodeFailureMetrics, userStateIndexMetrics, webReadModelStreamMetrics).foreach(_ => ())
    webRouteUsageMetrics.declareRoutes(routes.map(_._2))
    webHttpMetrics.declareRoutes(routes)
  }
}
