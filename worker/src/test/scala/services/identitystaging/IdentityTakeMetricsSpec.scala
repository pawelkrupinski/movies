package services.identitystaging

import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.metrics.PrometheusExposition
import ratchets.testsupport.ThePoint.thePoint

/** The takes the staging publisher reads, by basis, and the events it let go: every series is there from boot, at zero. */
class IdentityTakeMetricsSpec extends AnyFlatSpec with Matchers {
  private def exposed(registry: PrometheusRegistry): Seq[String] = PrometheusExposition.render(registry).linesIterator.toSeq

  "The take metrics" should "describe each series and export every basis of every country at zero from boot" in {
    val registry = new PrometheusRegistry()
    new IdentityTakeMetrics(Seq("pl"), registry)
    val lines = exposed(registry)
    lines should contain allOf (
      "# HELP kinowo_worker_identity_staging_dropped_total Identity staging events (take changes, waits) the staging publisher let go before writing them: 0 unless the staging screen misses something.",
      "# TYPE kinowo_worker_identity_staging_dropped_total counter",
      "kinowo_worker_identity_staging_dropped_total{country=\"pl\"} 0.0",
      "# HELP kinowo_worker_identity_take_listings Listings in identity clusters, by the basis of their cluster's take, as the projection last wrote them.",
      "# TYPE kinowo_worker_identity_take_listings gauge",
      "kinowo_worker_identity_take_listings{basis=\"OwnMatch\",country=\"pl\"} 0.0",
      "# HELP kinowo_worker_identity_takes Identity clusters by the basis of their take (matched or unmatched), as the projection last wrote them.",
      "# TYPE kinowo_worker_identity_takes gauge",
      "kinowo_worker_identity_takes{basis=\"OwnMatch\",country=\"pl\"} 0.0")
  }

  it should "hold what each basis holds now, a basis not reported back at zero, and count the events let go" in {
    val registry = new PrometheusRegistry()
    val metrics  = new IdentityTakeMetrics(Seq("pl"), registry).forCountry("de")
    metrics.held(Map("NoEvidence" -> 2, "OwnMatch" -> 1, "Unheard" -> 7), Map("NoEvidence" -> 5))
    metrics.held(Map("NoEvidence" -> 3), Map("OwnMatch" -> 4))
    metrics.dropped(2)
    metrics.dropped(3)
    val lines = exposed(registry)
    lines should contain allOf (
      "kinowo_worker_identity_takes{basis=\"NoEvidence\",country=\"de\"} 3.0",
      "kinowo_worker_identity_takes{basis=\"OwnMatch\",country=\"de\"} 0.0",
      "kinowo_worker_identity_takes{basis=\"Unheard\",country=\"de\"} 7.0",
      "kinowo_worker_identity_take_listings{basis=\"NoEvidence\",country=\"de\"} 0.0",
      "kinowo_worker_identity_take_listings{basis=\"OwnMatch\",country=\"de\"} 4.0",
      "kinowo_worker_identity_takes{basis=\"NoEvidence\",country=\"pl\"} 0.0")
    thePoint {
      lines should contain ("kinowo_worker_identity_staging_dropped_total{country=\"de\"} 5.0")
    }
  }
}
