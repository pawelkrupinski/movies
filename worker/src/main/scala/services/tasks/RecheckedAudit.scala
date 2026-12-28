package services.tasks

import models.CardId

import java.time.Clock

import scala.concurrent.duration.*
import scala.util.Random

import io.prometheus.metrics.core.metrics.Counter
import io.prometheus.metrics.model.registry.PrometheusRegistry
import play.api.Logging
import models.TaskType
import settings.AuditSample
import models.EnqueueResult

/**
 * A RUNTIME INVARIANT, CHECKED BY SAMPLE: every run draws `sampleSize` ids at random, asks `check`
 * whether each still holds, and counts a violation only once it has SURVIVED A RE-CHECK
 * `recheckAfter` later.
 *
 * The re-check is what lets the alert on it be strict. Each invariant here compares two things
 * the pipeline writes a moment apart — a source row and the card projected from it, a rendered
 * file and the `web_movies` field naming it — so a sample landing between the two writes sees a
 * difference that is simply in flight. Seen again a quarter of an hour later, it is not in flight.
 *
 * THE RE-CHECK IS A TASK, NOT A MEMORY. The recurring run is enqueued by one replica's claimed
 * tick but executed by whichever replica's TaskWorker claims it, so suspects held in memory would
 * be lost half the time. Carried in a delayed task's payload, they are re-checked by whoever runs
 * next, and a restart in between loses nothing.
 *
 * `check` answers None when the id cannot be judged at all (a read failed, or the id is no longer
 * one the invariant is about) — that is not a pass, and it is not counted — `Some(Nil)` when the
 * invariant holds, and `Some(problems)` naming what differs when it does not.
 */
final class RecheckedAudit(
  name:         String,
  taskType:     TaskType,
  queue:        TaskProducer,
  metrics:      RecheckedAudit.Metrics,
  clock:        Clock,
  sampleSize:   AuditSample,
  recheckAfter: RecheckedAudit.RecheckDelay = RecheckedAudit.RecheckDelay(RecheckedAudit.RecheckAfter),
  random:       Random
)(check: CardId => Option[Seq[String]]) extends Logging {
  import RecheckedAudit.*

  /** The recurring run: sample `ids`, and queue a re-check of whatever violated. Returns the ids
   *  queued for the re-check. */
  def sample(ids: Seq[CardId]): Seq[CardId] = {
    // Twice the sample drawn at most, so a run over ids that mostly cannot be judged still ends.
    val judged   = random.shuffle(ids).iterator.take(sampleSize.value * 2).flatMap(id => check(id).map(id -> _)).take(sampleSize.value).toSeq
    val suspects = suspectsOf(judged)
    metrics.audited(judged.size)
    metrics.suspected(suspects.size)
    if suspects.nonEmpty then queueRecheck(suspects, judged.size)
    suspects
  }

  /** Queue `suspects` (of `judged` sampled) for the re-check `recheckAfter` from now. Each sample's suspects go under a
   *  field of their own, so a re-check still WAITING (one dedup key per audit) takes them on beside its own instead of
   *  the enqueue deduping them away unchecked. */
  private def queueRecheck(suspects: Seq[CardId], judged: Int): Unit = {
    val dedupKey = s"$name-recheck"
    val fields   = Map(s"$IdsKey.${new java.util.UUID(random.nextLong(), random.nextLong())}" -> suspects.mkString(Separator))
    val now      = clock.instant()
    val enqueued = queue.enqueue(taskType, dedupKey, fields, submittedAt = now, notBefore = Some(now.plusMillis(recheckAfter.value.toMillis)))
    val joined   = enqueued == EnqueueResult.Duplicate && queue.amendWaiting(dedupKey, fields)
    logger.info(s"$name audit: ${suspects.size} of $judged sampled differ, re-checked in ${recheckAfter.value.toMinutes}m " +
      s"(${queuedNote(enqueued, joined)}): ${suspects.take(LoggedIds).mkString(", ")}")
  }

  /** The re-check: every id that still violates is CONFIRMED — counted, and logged with what
   *  differs. Returns the confirmed ids with their problems. */
  def recheck(ids: Seq[CardId]): Seq[(CardId, Seq[String])] = {
    val confirmed = ids.flatMap(id => check(id).filter(_.nonEmpty).map(id -> _))
    metrics.confirmed(confirmed.size)
    confirmed.take(LoggedIds).foreach { case (id, problems) =>
      logger.error(s"$name audit: $id still differs ${recheckAfter.value.toMinutes}m after it was first seen: ${problems.mkString("; ")}")
    }
    if confirmed.sizeIs > LoggedIds then logger.error(s"$name audit: ${confirmed.size - LoggedIds} more confirmed, not listed.")
    confirmed
  }

  /** Run whichever of the two a task asks for: a re-check when it carries ids, else a sample of
   *  what `ids` returns (None when those could not be read completely — nothing is sampled). */
  def handle(task: Task, ids: () => Option[Seq[CardId]]): HandlerOutcome =
    carriedIds(task.payload).fold(sampleRun(ids)) { carried => val _ = recheck(carried); HandlerOutcome.Done } // what it confirms is logged and counted inside

  /** A sample task: sample what `ids` reads, or skip the run when that read was incomplete. */
  private def sampleRun(ids: () => Option[Seq[CardId]]): HandlerOutcome = ids() match {
    case Some(all) => val _ = sample(all); HandlerOutcome.Done // its suspects are counted and queued inside
    case None =>
      logger.warn(s"$name audit: the id read did not complete — nothing sampled this run.")
      HandlerOutcome.Skipped
  }
}

object RecheckedAudit {

  /** How long a suspect finding waits before it is re-checked and counted. */
  final case class RecheckDelay(value: FiniteDuration) extends AnyVal

  /** The sampled ids whose invariant did not hold. */
  private[tasks] def suspectsOf(judged: Seq[(CardId, Seq[String])]): Seq[CardId] =
    judged.collect { case (id, problems) if problems.nonEmpty => id }

  /** What became of a re-check's enqueue, for the log: `joined` when a duplicate's waiting task took the suspects on. */
  private[tasks] def queuedNote(enqueued: EnqueueResult, joined: Boolean): String = enqueued match {
    case EnqueueResult.Duplicate if joined => "joined the waiting re-check"
    case EnqueueResult.Duplicate           => "NOT queued: the re-check is running"
    case EnqueueResult.Added               => "Added"
    case EnqueueResult.Failed(reason)      => s"Failed($reason)"
  }

  /** The ids a re-check task carries — every sample's that joined it — or None for a sample task. */
  private def carriedIds(payload: Map[String, String]): Option[Seq[CardId]] = {
    val fields = payload.collect { case (k, v) if k == IdsKey || k.startsWith(s"$IdsKey.") => v }
    Option.when(fields.nonEmpty)(fields.iterator.flatMap(_.split(Separator)).filter(_.nonEmpty).map(CardId(_)).toSeq.distinct)
  }

  /** Longer than any in-flight gap it has to see past: the change stream applies a write in
   *  seconds (its apply-lag alert is at ten minutes), a finished render re-projects its film at
   *  once. A difference still there after fifteen minutes is not in flight. */
  val RecheckAfter: FiniteDuration = 15.minutes
  val IdsKey    = "ids"
  private val Separator = "\n"
  private val LoggedIds = 20

  /** What an audit counts: ids judged by a sample, those that differed on it, and those that
   *  still differed at their re-check. The rule reads confirmed over audited. */
  trait Metrics {
    def audited(n: Int): Unit
    def suspected(n: Int): Unit
    def confirmed(n: Int): Unit
  }

  /** One audit's three counter families, each spelled out whole (the client appends `_total`).
   *  Literal names rather than one prefix interpolated three ways, so the build's metric scans
   *  (deploy.GrafanaMetricCoverageSpec) can read every family the worker registers out of its
   *  source — an interpolated `s"$prefix_audited"` is a name no scan can see. */
  final case class Names(audited: String, suspects: String, confirmed: String)

  object Names {
    val ReadModelContent: Names = Names(
      "kinowo_worker_readmodel_content_audited",
      "kinowo_worker_readmodel_content_audit_suspects",
      "kinowo_worker_readmodel_content_audit_confirmed")
    val ShareCards: Names = Names(
      "kinowo_worker_share_cards_audited",
      "kinowo_worker_share_cards_audit_suspects",
      "kinowo_worker_share_cards_audit_confirmed")
  }

  /** One audit's three counters ([[Names]]), registered once with a leading `country` label (see
   *  [[modules.wiring.WorkerMetrics]]). Counters, not a gauge of the last run's findings: a run
   *  executes on whichever replica claims it, and a gauge would freeze at its last value on the
   *  replica that stopped running it. Counters from every replica `sum` correctly. */
  final class Series(names: Names, invariant: String, countryCodes: Seq[String], registry: PrometheusRegistry) {
    private val auditedCounter = Counter.builder().name(names.audited)
      .help(s"Ids sampled and judged by the $invariant audit.").labelNames("country").register(registry)
    private val suspectsCounter = Counter.builder().name(names.suspects)
      .help(s"Sampled ids that broke the $invariant invariant when sampled, queued for a re-check fifteen minutes later.")
      .labelNames("country").register(registry)
    private val confirmedCounter = Counter.builder().name(names.confirmed)
      .help(s"Ids that STILL broke the $invariant invariant at their re-check: a violation, not a write in flight.")
      .labelNames("country").register(registry)
    countryCodes.foreach { c => auditedCounter.labelValues(c); suspectsCounter.labelValues(c); confirmedCounter.labelValues(c) }

    def forCountry(code: String): Metrics = new Metrics {
      def audited(n: Int): Unit   = if n > 0 then auditedCounter.labelValues(code).inc(n.toDouble)
      def suspected(n: Int): Unit = if n > 0 then suspectsCounter.labelValues(code).inc(n.toDouble)
      def confirmed(n: Int): Unit = if n > 0 then confirmedCounter.labelValues(code).inc(n.toDouble)
    }

    /** Test seam: (audited, suspects, confirmed) so far for `code`. */
    def counts(code: String): (Double, Double, Double) =
      (auditedCounter.labelValues(code).get(), suspectsCounter.labelValues(code).get(), confirmedCounter.labelValues(code).get())
  }
}

/** Runs one [[RecheckedAudit]]'s task: a sample over what `ids` reads, or the re-check a sample
 *  queued. */
final class RecheckedAuditWork(val taskType: TaskType, audit: RecheckedAudit, ids: () => Option[Seq[CardId]]) extends TaskWork {
  def handle(task: Task): HandlerOutcome = audit.handle(task, ids)
}
