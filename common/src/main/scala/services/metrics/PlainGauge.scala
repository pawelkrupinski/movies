package services.metrics

import io.prometheus.metrics.core.metrics.Gauge
import io.prometheus.metrics.model.registry.PrometheusRegistry

/** A settable gauge registered on a registry: its name, its help and its label names, which every census and series
 *  class spelt out as the same five-line builder chain. */
object PlainGauge {
  def register(registry: PrometheusRegistry, name: String, help: String, labelNames: String*): Gauge =
    Gauge.builder().name(name).help(help).labelNames(labelNames*).register(registry)
}
