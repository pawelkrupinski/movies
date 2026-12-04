package services.identity.adapters

import services.identitymodel.IdentityModelGauges
import services.metrics.{ExpositionSamples, PrometheusExposition}
import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The held gauges draw both holds of a take on its answers -- the input gate's listings and the agreement stage's
 *  previous takes standing while a refreshed answer's questions are checked -- so one pair of alerts
 *  (IdentityInputGateStuck / IdentityInputGateWaitsLong) pages on either. */
class IdentityModelGaugesSpec extends AnyFlatSpec with Matchers {
  import PrometheusExposition.render
  import ExpositionSamples.sample

  "the held gauges" should "draw the input gate's held listings and its oldest wait" in {
    val registry = new PrometheusRegistry()
    val gauges   = new IdentityModelGauges(Seq("us"), registry)
    gauges.forCountry("us").held(2, 30.0)
    def read(name: String) = sample(render(registry), name, """country="us"""")
    read("kinowo_worker_identity_model_held_listings") shouldBe Some(2.0)
    read("kinowo_worker_identity_model_held_oldest_seconds") shouldBe Some(30.0)
  }
}
