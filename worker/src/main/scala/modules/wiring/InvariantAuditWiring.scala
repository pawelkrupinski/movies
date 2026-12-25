package modules.wiring

import scala.concurrent.duration.*

import services.readmodel.ReadModelContentAudit
import services.sharecards.ShareCardAudit
import services.tasks.{ClaimedEnqueueReaper, RecheckedAudit, RecheckedAuditWork, TaskWork}
import models.Enqueued
import models.TaskType
import settings.{ReadModelAuditSample, ShareCardAuditSample}

/** ── Runtime invariants checked by sample ─────────────────────────────────────
 *  Two hourly audits on the task queue, each a claimed recurring enqueue (one replica per window)
 *  whose finds are re-checked fifteen minutes later before they count — see [[RecheckedAudit]]:
 *   - READ-MODEL CONTENT: sampled cards against what the projection derives from their source
 *     rows now ([[ReadModelContentAudit]]);
 *   - SHARE CARDS: sampled `web_movies.shareCard` pointers against the card directory
 *     ([[ShareCardAudit]]) — only where this worker has the directory. */
trait InvariantAuditWiring { self: WorkerWiring =>
  private val ContentAuditInterval = 1.hour
  private val ContentAuditInitialDelay = 20.minutes
  private val ShareCardAuditInterval = 1.hour
  private val ShareCardAuditInitialDelay = 25.minutes

  lazy val readModelContentAudit: RecheckedAudit =
    new RecheckedAudit("read-model-content", TaskType.AuditReadModelContent, taskQueue,
      workerMetrics.readModelContentAudit.forCountry(country.code), clock,
      sampleSize = configuration.readModelAuditSample(ReadModelAuditSample(50)), random = new scala.util.Random())(
      // each card's check reads the latest title year once, as it starts (CLAUDE.md, "Read once")
      ReadModelContentAudit.differences(_, movieRepository, readModelRepository, ratingGate)(using services.evidence.LatestTitleYear.of(clock)))

  lazy val shareCardAudit: RecheckedAudit =
    new RecheckedAudit("share-card", TaskType.AuditShareCards, taskQueue,
      workerMetrics.shareCardAudit.forCountry(country.code), clock,
      sampleSize = configuration.shareCardAuditSample(ShareCardAuditSample(50)), random = new scala.util.Random())(
      ShareCardAudit.check(_, readModelRepository, shareCardStore))

  lazy val auditHandlers: Seq[TaskWork] =
    Seq(new RecheckedAuditWork(TaskType.AuditReadModelContent, readModelContentAudit, () => readModelRepository.findAllMovieIdsChecked().answered)) ++
    Option.when(shareCardsEnabled)(
      new RecheckedAuditWork(TaskType.AuditShareCards, shareCardAudit, () => ShareCardAudit.ids(readModelRepository)))

  /** Hourly each, the first well after boot so it never lands on the boot heal. */
  lazy val auditReapers: Seq[ClaimedEnqueueReaper] = managedResources.stoppingEach({
    def enqueue(taskType: TaskType, key: String): () => Enqueued =
      () => taskQueue.enqueued(taskType, key, submittedAt = clock.instant())
    Seq(new ClaimedEnqueueReaper("read-model-content-audit",
      enqueue(TaskType.AuditReadModelContent, "read-model-content-audit"), ContentAuditInterval, ContentAuditInitialDelay, scheduledRunStore, clock, ticks = ticks, threadPools = threadPools)) ++
    Option.when(shareCardsEnabled)(new ClaimedEnqueueReaper("share-card-audit",
      enqueue(TaskType.AuditShareCards, "share-card-audit"), ShareCardAuditInterval, ShareCardAuditInitialDelay, scheduledRunStore, clock, ticks = ticks, threadPools = threadPools))
  })
}
