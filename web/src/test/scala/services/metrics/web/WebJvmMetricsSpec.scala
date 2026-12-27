package services.metrics.web

import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The web's process registry: built bare it reads nothing of the process; the root's [[WebJvmMetrics.registered]] carries
 *  the JVM collectors (CLAUDE.md, "No IO at construction"). */
class WebJvmMetricsSpec extends AnyFlatSpec with Matchers {

  "a WebJvmMetrics built bare" should "render only what its registry was handed, no JVM collector" in {
    val registry = new PrometheusRegistry()
    new WebJvmMetrics(registry).render() should not include "jvm_"
  }

  "the root's registered one" should "carry the JVM collectors" in {
    org.slf4j.LoggerFactory.getLogger("WebJvmMetricsSpec") // the log-line counter attaches to logback: wait out its initialisation
    WebJvmMetrics.registered().render() should include("jvm_memory")
  }
}
