package services.metrics.web

import io.prometheus.metrics.model.registry.PrometheusRegistry
import services.metrics.{JvmProcessMetrics, LogLevelMetrics, PrometheusExposition}

/**
 * The web app's Prometheus registry, carrying the JVM + process resource
 * collectors — the web-side counterpart to the worker's [[modules.wiring.WorkerMetrics]].
 *
 * WHY: until this existed the web app exported only hand-rendered business
 * gauges (`kinowo_uptime_*`, `kinowo_web_movies_served`), so every JVM question
 * about it — heap headroom against `-Xmx384m`, GC pauses, non-heap creep, thread
 * count — was answerable only through Fly's host metrics, which see machine RAM
 * and not the heap inside it. The worker has had `jvm_*` / `process_*` since the
 * CPU-credit investigation; this gives the Fly-health dashboard the same panel
 * for web.
 *
 * No `country` label: these are process-level facts about one JVM, and a web
 * deployment already serves exactly one country per pod (`KINOWO_COUNTRY`),
 * so the scrape's `app` label identifies the country's process on its own (see
 * infra/nix/files/monitoring/scrape-kinowo-apps.yaml).
 *
 * One instance per process, built in [[modules.webwiring.Wiring]] by [[WebJvmMetrics.registered]] — the collector names
 * may be registered only once per registry. The collectors are registered there, never by the constructor: reading the
 * process's perf data and attaching to the logger are effects the root runs (CLAUDE.md, "No IO at construction").
 *
 * The registry is the PROCESS-WIDE one, not a JVM-only one: [[WebHttpMetrics]]
 * registers `kinowo_web_http_*` on it and [[WebHostMetrics]] registers
 * `kinowo_web_host_*`, so [[render]] emits all of them and the `/metrics` body
 * keeps its single shape. Anything else that needs a Prometheus metric on the
 * web side belongs here as well — a second registry would need a second thing
 * appended to the endpoint for no gain.
 */
class WebJvmMetrics(val registry: PrometheusRegistry) {

  /** The registry's current snapshot as Prometheus text exposition — `jvm_*`,
   *  `process_*` AND the `kinowo_web_http_*` request families — appended to the
   *  `/metrics` body by [[controllers.MetricsController]]. */
  def render(): String = PrometheusExposition.render(registry)
}

object WebJvmMetrics {
  /** The process's registry with the JVM and process collectors and the WARN and ERROR line counter
   *  (`kinowo_web_log_events_total`, alerted on by `WebErrorLogRate`) registered: what the root builds, once. */
  def registered(): WebJvmMetrics = {
    val registry = new PrometheusRegistry()
    JvmProcessMetrics.register(registry)
    val _ = LogLevelMetrics.web(registry).attach() // attached for its side effect: the gauges read the live levels
    new WebJvmMetrics(registry)
  }
}
