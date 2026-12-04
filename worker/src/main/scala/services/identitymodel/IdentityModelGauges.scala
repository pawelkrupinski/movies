package services.identitymodel

import services.identity.BatchReads
import io.prometheus.metrics.core.metrics.{Counter, Gauge, Histogram}
import io.prometheus.metrics.model.registry.PrometheusRegistry

/**
 * The incremental identity model (`IdentityModelService`), per country:
 *
 *  - `kinowo_worker_identity_model_families` — families the model holds after its last drain;
 *  - `kinowo_worker_identity_model_resolved_total` — families re-resolved, summed over drains: the
 *    work the pipeline's events cost (rate() of it is the model's load);
 *  - `kinowo_worker_identity_model_events_total` — venue scrapes and observations drained, by kind;
 *  - `kinowo_worker_identity_model_drain_seconds` — how long the last drain that did work took;
 *  - `kinowo_worker_identity_model_rebuilds_total` — drains that failed and rebuilt the model from
 *    its store (0 is healthy);
 *  - `kinowo_worker_identity_model_takeup_failures_total` — take-ups that failed, each leaving the
 *    model down until a retry succeeds (0 is healthy);
 *  - `kinowo_worker_identity_model_largest_family_listings` / `_largest_family_nodes` — the largest
 *    family's listings and the most evidence nodes any family holds;
 *  - `kinowo_worker_identity_model_large_families` — families larger than one region: each
 *    resolves slowly whenever anything in it moves (0 is healthy);
 *  - `kinowo_worker_identity_history_dropped_total` — identity history entries dropped because its
 *    writer's queue was full (0 is healthy);
 *  - `kinowo_worker_identity_questions_settled_unavailable_total{reason}` — questions given up on as unavailable
 *    (`failed` / `turned-away`, their kind's give-up count in a row, [[services.tmdb.QuestionMemory]]): each ends the
 *    waits on it, the takes decided without it (R1: every wait ends);
 *  - the model's input gate (docs/design/identity-structural-fixes.md, fix 1), which no replay runs:
 *    `kinowo_worker_identity_model_held_listings` — listings whose newest version it holds on their own questions;
 *    `kinowo_worker_identity_model_held_oldest_seconds` — how long the oldest of them has waited (0 with none: something
 *    stuck shows here and pages, `IdentityGateStuck`); `kinowo_worker_identity_model_promoted_total{at}` — held listings
 *    taken in, at a drain or by a take-up (`at="boot"`: answered while the worker was down), or past the hold's bound
 *    (`at="bound"`: the backstop -- something the queue does not reach);
 *    `kinowo_worker_identity_model_hold_seconds` — how long each waited. The agreement stage's previous takes standing
 *    while their cluster's take waits on a refreshed answer's questions ([[standing]]) count in the same series: their
 *    listings held, their oldest wait, one past the same bound at `at="bound"`.
 *
 *  - `kinowo_worker_identity_batch_reads{kind}` — what the model's last batch or take-up READ ([[services.identity.BatchReads]],
 *    the stage-0 measure of docs/design/resolver-answer-snapshot.md): `asks`, `repeats` (a question asked twice in one
 *    resolve) and the answers read in more than one version, by what the two reads were (`version_context_region`,
 *    `version_prefetch_single`, `version_in_resolve`, `version_outside`); `untracked` asks went uncompared (the batch's
 *    memory bound). A measurement, never alerted.
 *
 * Every country's series exist from boot: the counters at 0, the gauges at NaN until the first drain measures
 * them (a 0 would claim an empty model). A country whose model is off keeps them so.
 */
final class IdentityModelGauges(countryCodes: Seq[String], registry: PrometheusRegistry) {

  private val families: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_model_families")
    .help("Families the incremental identity model holds after its last drain.")
    .labelNames("country")
    .register(registry)

  private val batchReads: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_batch_reads")
    .help("What the identity model's last batch or take-up read, by kind: asks, repeats within a resolve, answers read in more than one version (version_*), asks not compared (untracked).")
    .labelNames("country", "kind")
    .register(registry)

  private val historyDropped: Counter = Counter.builder()
    .name("kinowo_worker_identity_history_dropped_total")
    .help("Identity history entries dropped because its writer's queue was full (the history is diagnostic: never back-pressure).")
    .labelNames("country")
    .register(registry)

  /** Count `n` history entries dropped for `country` ([[services.tmdb.AsyncIdentityHistory]]). */
  def historyDropped(country: String)(n: Long): Unit = historyDropped.labelValues(country).inc(n.toDouble)

  private val settledUnavailable: Counter = Counter.builder()
    .name("kinowo_worker_identity_questions_settled_unavailable_total")
    .help("Identity questions given up on as unavailable, by reason: asked their kind's give-up count in a row and failed " +
      "(failed) or were turned away by the host's breaker or pace (turned-away). Each is final data: the takes waiting on it " +
      "are decided without it.")
    .labelNames("country", "reason")
    .register(registry)

  /** Count one question of `country`'s settled unavailable for `reason` ([[services.tmdb.QuestionMemory.Unavailable]]). */
  def settledUnavailable(country: String)(reason: String): Unit = settledUnavailable.labelValues(country, reason).inc()

  private val resolved: Counter = Counter.builder()
    .name("kinowo_worker_identity_model_resolved_total")
    .help("Families the incremental identity model re-resolved, summed over its drains.")
    .labelNames("country")
    .register(registry)

  private val events: Counter = Counter.builder()
    .name("kinowo_worker_identity_model_events_total")
    .help("Events the incremental identity model drained, by kind (venue scrapes, observations).")
    .labelNames("country", "kind")
    .register(registry)

  private val seconds: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_model_drain_seconds")
    .help("Wall-clock seconds the model's last working drain took.")
    .labelNames("country")
    .register(registry)

  private val rebuilds: Counter = Counter.builder()
    .name("kinowo_worker_identity_model_rebuilds_total")
    .help("Drains that failed and rebuilt the incremental identity model from its store (0 is healthy).")
    .labelNames("country")
    .register(registry)

  private val takeUpFailures: Counter = Counter.builder()
    .name("kinowo_worker_identity_model_takeup_failures_total")
    .help("Take-ups of the incremental identity model that failed, leaving it down until a retry succeeds (0 is healthy).")
    .labelNames("country")
    .register(registry)

  private val largestListings: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_model_largest_family_listings")
    .help("Listings in the incremental identity model's largest family.")
    .labelNames("country")
    .register(registry)

  private val largestNodes: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_model_largest_family_nodes")
    .help("The most evidence nodes any family of the incremental identity model holds.")
    .labelNames("country")
    .register(registry)

  private val large: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_model_large_families")
    .help("Families of the incremental identity model larger than one region (0 is healthy).")
    .labelNames("country")
    .register(registry)

  private val held: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_model_held_listings")
    .help("Listings whose newest version the identity model's input gate holds until their own questions are answered.")
    .labelNames("country")
    .register(registry)

  private val heldOldest: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_model_held_oldest_seconds")
    .help("Seconds the oldest listing the identity model's input gate holds has waited (0 with none held).")
    .labelNames("country")
    .register(registry)

  private val present: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_model_present_listings")
    .help("Listings the identity model holds that are billed now (with showtimes), after its last drain or take-up.")
    .labelNames("country")
    .register(registry)

  private val kept: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_model_kept_listings")
    .help("Departed listings the identity model holds as kept inputs (ListingRetention: a billed listing relates to them by title).")
    .labelNames("country")
    .register(registry)

  private val departed: Gauge = Gauge.builder()
    .name("kinowo_worker_identity_model_departed_listings")
    .help("Departed listings the identity model's store holds as inputs, within the retention window (identity_retained).")
    .labelNames("country")
    .register(registry)

  private val twinsDeleted: Counter = Counter.builder()
    .name("kinowo_worker_identity_model_retained_twins_deleted_total")
    .help("Departed listings deleted from identity_retained as twins of a listing its venue bills again under another key (at=boot: a take-up).")
    .labelNames("country", "at")
    .register(registry)

  private val promoted: Counter = Counter.builder()
    .name("kinowo_worker_identity_model_promoted_total")
    .help("Listings the identity model's input gate held and took in once answered: at a drain, or by a take-up (at=boot).")
    .labelNames("country", "at")
    .register(registry)

  private val holdSeconds: Histogram = Histogram.builder()
    .name("kinowo_worker_identity_model_hold_seconds")
    .help("Seconds each listing the identity model's input gate took in had waited on its own questions.")
    .labelNames("country")
    .classicUpperBounds(1, 5, 15, 30, 60, 120, 300, 900, 1800, 3600, 7200, 21600, 86400)
    .register(registry)

  countryCodes.foreach { c =>
    Seq(families, seconds, largestListings, largestNodes, large, held, heldOldest, present, kept, departed).foreach(_.labelValues(c).set(Double.NaN))
    IdentityModelGauges.BatchReadKinds.foreach(batchReads.labelValues(c, _).set(Double.NaN))
    Seq(resolved, rebuilds, takeUpFailures, historyDropped).foreach(_.labelValues(c))
    Seq("venue", "observation").foreach(events.labelValues(c, _))
    Seq("drain", "boot", "bound").foreach(promoted.labelValues(c, _))
    Seq("drain", "boot").foreach(twinsDeleted.labelValues(c, _))
    services.tmdb.QuestionMemory.Unavailable.Reasons.foreach(settledUnavailable.labelValues(c, _))
    holdSeconds.labelValues(c)
  }

  /** Each country's two holds of a take on its answers -- the input gate's listings ([[forCountry]]'s `held`) and the
   *  agreement stage's previous takes standing ([[standing]]) -- whose sum and oldest the held gauges draw: one bound
   *  (10 minutes), one pair of alerts (IdentityInputGateStuck / IdentityInputGateWaitsLong) for both. */
  // Each country's holds by part, updated -- and its two gauges drawn -- atomically per country (`compute` on its key),
  // so the gate's and the stage's reports never leave a gauge drawn from the other's stale half.
  private val holding = new java.util.concurrent.ConcurrentHashMap[String, Map[String, (Int, Double)]]()
  private val Gate  = "gate"
  private val Stage = "stage"
  private def heldBy(country: String, by: String, count: Int, oldestSeconds: Double): Unit = {
    holding.compute(country, (_, had) => {
      val parts = Option(had).getOrElse(Map.empty) + (by -> (count, oldestSeconds))
      held.labelValues(country).set(parts.valuesIterator.map(_._1).sum.toDouble)
      heldOldest.labelValues(country).set(parts.valuesIterator.map(_._2).max)
      parts
    })
    ()
  }

  /** The agreement stage's previous takes standing while their cluster's take waits (`AgreementStage.standing`), after
   *  each apply that read anything: their listings and oldest wait join the gate's in the held gauges; one past the bound
   *  counts as a listing taken in at it (`promoted_total{at="bound"}`); how long each stood, in the hold histogram. */
  def standing(country: String): services.identity.agreement.AgreementStage.Metrics = applied => {
    heldBy(country, Stage, applied.held.listings, applied.held.oldestSeconds)
    if (applied.holdsBounded.nonEmpty) promoted.labelValues(country, "bound").inc(applied.holdsBounded.size.toDouble)
    (applied.holdsEnded ++ applied.holdsBounded).foreach(holdSeconds.labelValues(country).observe)
  }

  private def setBatchReads(country: String, counts: BatchReads.Counts): Unit =
    IdentityModelGauges.BatchReadKinds.zip(IdentityModelGauges.valuesOf(counts)).foreach { case (kind, value) =>
      batchReads.labelValues(country, kind).set(value.toDouble)
    }

  def forCountry(country: String): IdentityModelMetrics = new IdentityModelMetrics {
    def batch(batch: ModelBatch): Unit = {
      families.labelValues(country).set(batch.families.toDouble)
      resolved.labelValues(country).inc(batch.familiesResolved.toDouble)
      events.labelValues(country, "venue").inc(batch.venues.toDouble)
      events.labelValues(country, "observation").inc(batch.observations.toDouble)
      seconds.labelValues(country).set(batch.seconds)
      largestListings.labelValues(country).set(batch.sizes.largestListings.toDouble)
      largestNodes.labelValues(country).set(batch.sizes.largestNodes.toDouble)
      large.labelValues(country).set(batch.sizes.large.toDouble)
      setBatchReads(country, batch.reads)
    }
    def rebuilt(): Unit = rebuilds.labelValues(country).inc()
    def takeUpFailed(): Unit = takeUpFailures.labelValues(country).inc()
    override def held(count: Int, oldestSeconds: Double): Unit = heldBy(country, Gate, count, oldestSeconds)
    override def twinsDeleted(count: Int, atBoot: Boolean): Unit =
      IdentityModelGauges.this.twinsDeleted.labelValues(country, if (atBoot) "boot" else "drain").inc(count.toDouble)
    override def retention(present: Int, kept: Int, departed: Int): Unit = {
      IdentityModelGauges.this.present.labelValues(country).set(present.toDouble)
      IdentityModelGauges.this.kept.labelValues(country).set(kept.toDouble)
      IdentityModelGauges.this.departed.labelValues(country).set(departed.toDouble)
    }
    override def bounded(heldSeconds: Seq[Double]): Unit = {
      IdentityModelGauges.this.promoted.labelValues(country, "bound").inc(heldSeconds.size.toDouble)
      heldSeconds.foreach(holdSeconds.labelValues(country).observe)
    }
    override def promoted(heldSeconds: Seq[Double], atBoot: Boolean): Unit = {
      IdentityModelGauges.this.promoted.labelValues(country, if (atBoot) "boot" else "drain").inc(heldSeconds.size.toDouble)
      heldSeconds.foreach(holdSeconds.labelValues(country).observe)
    }
  }
}

object IdentityModelGauges {
  /** The `kind` label's values, in the order of [[valuesOf]]. */
  val BatchReadKinds: Seq[String] = Seq("asks", "repeats", "version_context_region", "version_prefetch_single",
    "version_in_resolve", "version_outside", "untracked")
  private def valuesOf(c: BatchReads.Counts): Seq[Long] =
    Seq(c.asks, c.repeats, c.contextRegion, c.prefetchSingle, c.inResolve, c.outside, c.untracked)
}
