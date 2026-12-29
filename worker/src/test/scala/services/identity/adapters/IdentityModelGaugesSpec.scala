package services.identity.adapters

import services.identitymodel.{IdentityModelGauges, IdentityModelMetrics, ModelBatch}
import ratchets.testsupport.ThePoint.thePoint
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

  private def gaugesOf(): (PrometheusRegistry, IdentityModelGauges) = {
    val registry = new PrometheusRegistry()
    (registry, new IdentityModelGauges(Seq("us"), registry))
  }
  private def read(registry: PrometheusRegistry, name: String, labels: String) = sample(render(registry), name, labels)

  "every series" should "exist from boot: the counters at 0 under each label value, the gauges at NaN" in {
    val (registry, _) = gaugesOf()
    def at(name: String, labels: String) = read(registry, name, labels)
    Seq("venue", "observation").foreach(kind => at("kinowo_worker_identity_model_events_total", s"""country="us",kind="$kind"""") shouldBe Some(0.0))
    Seq("drain", "boot", "bound").foreach(phase => at("kinowo_worker_identity_model_promoted_total", s"""at="$phase",country="us"""") shouldBe Some(0.0))
    Seq("drain", "boot").foreach(phase => at("kinowo_worker_identity_model_retained_twins_deleted_total", s"""at="$phase",country="us"""") shouldBe Some(0.0))
    Seq("kinowo_worker_identity_model_resolved_total", "kinowo_worker_identity_model_rebuilds_total",
      "kinowo_worker_identity_model_takeup_failures_total", "kinowo_worker_identity_history_dropped_total",
      "kinowo_worker_identity_store_unread_total").foreach(name => read(registry, name, """country="us"""") shouldBe Some(0.0))
    IdentityModelGauges.BatchReadKinds.foreach(kind => at("kinowo_worker_identity_batch_reads", s"""country="us",kind="$kind"""").exists(_.isNaN) shouldBe true)
    read(registry, "kinowo_worker_identity_model_families", """country="us"""").exists(_.isNaN) shouldBe true
  }

  "a drained batch" should "count its venues and its observations apart, and set the family gauges" in {
    val (registry, gauges) = gaugesOf()
    gauges.forCountry("us").batch(ModelBatch(venues = 3, observations = 5, familiesResolved = 7, families = 11, seconds = 1.5,
      sizes = services.identity.IncrementalResolver.FamilySizes(
        Seq(services.identity.IncrementalResolver.FamilySize(13, 2, 3, Nil)), largestNodes = 17, large = 19, regionBatch = 23)))
    read(registry, "kinowo_worker_identity_model_events_total", """country="us",kind="venue"""") shouldBe Some(3.0)
    read(registry, "kinowo_worker_identity_model_events_total", """country="us",kind="observation"""") shouldBe Some(5.0)
    read(registry, "kinowo_worker_identity_model_resolved_total", """country="us"""") shouldBe Some(7.0)
    read(registry, "kinowo_worker_identity_model_families", """country="us"""") shouldBe Some(11.0)
    read(registry, "kinowo_worker_identity_model_drain_seconds", """country="us"""") shouldBe Some(1.5)
    read(registry, "kinowo_worker_identity_model_largest_family_listings", """country="us"""") shouldBe Some(13.0)
    read(registry, "kinowo_worker_identity_model_largest_family_nodes", """country="us"""") shouldBe Some(17.0)
    read(registry, "kinowo_worker_identity_model_large_families", """country="us"""") shouldBe Some(19.0)
  }

  "the held listings taken in past the bound" should "count under at=bound and observe their waits" in {
    val (registry, gauges) = gaugesOf()
    gauges.forCountry("us").bounded(Seq(700.0, 800.0))
    read(registry, "kinowo_worker_identity_model_promoted_total", """at="bound",country="us"""") shouldBe Some(2.0)
    read(registry, "kinowo_worker_identity_model_promoted_total", """at="drain",country="us"""") shouldBe Some(0.0)
    read(registry, "kinowo_worker_identity_model_hold_seconds_count", """country="us"""") shouldBe Some(2.0)
  }

  "the documents a round fetched for nothing" should "be counted, none for a round that fetched none" in {
    val (registry, gauges) = gaugesOf()
    gauges.storeUnread("us")(0L)
    read(registry, "kinowo_worker_identity_store_unread_total", """country="us"""") shouldBe Some(0.0)
    gauges.storeUnread("us")(4L)
    read(registry, "kinowo_worker_identity_store_unread_total", """country="us"""") shouldBe Some(4.0)
  }

  "the history and the settled questions" should "be counted by country and reason" in {
    val (registry, gauges) = gaugesOf()
    gauges.historyDropped("us")(3L)
    gauges.settledUnavailable("us")("failed")
    read(registry, "kinowo_worker_identity_history_dropped_total", """country="us"""") shouldBe Some(3.0)
    read(registry, "kinowo_worker_identity_questions_settled_unavailable_total", """country="us",reason="failed"""") shouldBe Some(1.0)
  }

  "every metric" should "carry a help text" in {
    val (registry, _) = gaugesOf()
    val helps = render(registry).linesIterator.filter(_.startsWith("# HELP kinowo_worker_identity_")).toSeq
    helps.size shouldBe 21
    helps.foreach(line => line.split(" ", 4).lift(3).exists(_.trim.nonEmpty) shouldBe true)
  }

  "the settled-unavailable counter" should "explain both reasons in its help" in {
    val (registry, _) = gaugesOf()
    val help = render(registry).linesIterator.find(_.startsWith("# HELP kinowo_worker_identity_questions_settled_unavailable_total ")).get
    help shouldBe "# HELP kinowo_worker_identity_questions_settled_unavailable_total Identity questions given up on as unavailable, by reason: " +
      "asked their kind's give-up count in a row and failed (failed) or were turned away by the host's breaker or pace (turned-away). " +
      "Each is final data: the takes waiting on it are decided without it."
  }

  "the failures of the model" should "count its rebuilds and its failed take-ups" in {
    val (registry, gauges) = gaugesOf()
    val metrics = gauges.forCountry("us")
    metrics.rebuilt(); metrics.rebuilt(); metrics.takeUpFailed()
    read(registry, "kinowo_worker_identity_model_rebuilds_total", """country="us"""") shouldBe Some(2.0)
    read(registry, "kinowo_worker_identity_model_takeup_failures_total", """country="us"""") shouldBe Some(1.0)
  }

  "the retention and the twins" should "set the listing gauges and count the twins by phase" in {
    val (registry, gauges) = gaugesOf()
    val metrics = gauges.forCountry("us")
    metrics.retention(present = 5, kept = 3, departed = 9)
    metrics.twinsDeleted(4, IdentityModelMetrics.Phase.Boot)
    thePoint {
      read(registry, "kinowo_worker_identity_model_present_listings", """country="us"""") shouldBe Some(5.0)
      read(registry, "kinowo_worker_identity_model_kept_listings", """country="us"""") shouldBe Some(3.0)
      read(registry, "kinowo_worker_identity_model_departed_listings", """country="us"""") shouldBe Some(9.0)
      read(registry, "kinowo_worker_identity_model_retained_twins_deleted_total", """at="boot",country="us"""") shouldBe Some(4.0)
      read(registry, "kinowo_worker_identity_model_retained_twins_deleted_total", """at="drain",country="us"""") shouldBe Some(0.0)
    }
  }

  "the listings taken in" should "count by phase and observe each wait" in {
    val (registry, gauges) = gaugesOf()
    gauges.forCountry("us").promoted(Seq(10.0, 20.0, 30.0), IdentityModelMetrics.Phase.Boot)
    read(registry, "kinowo_worker_identity_model_promoted_total", """at="boot",country="us"""") shouldBe Some(3.0)
    read(registry, "kinowo_worker_identity_model_hold_seconds_sum", """country="us"""") shouldBe Some(60.0)
  }
}
