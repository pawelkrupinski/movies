package modules.wiring

import scala.concurrent.duration.*

import services.readmodel.ReadModelContentAudit
import services.sharecards.ShareCardAudit
import services.tasks.{ClaimedEnqueueReaper, Enqueued, RecheckedAudit, RecheckedAuditHandler, TaskHandler}
import services.tasktypes.TaskType
import settings.{ReadModelAuditSample, ShareCardAuditSample}

/** ── Runtime invariants checked by sample ─────────────────────────────────────
 *  Two hourly audits on the task queue, each a claimed recurring enqueue (one replica per window)
 *  whose finds are re-checked fifteen minutes later before they count — see [[RecheckedAudit]]:
 *   - READ-MODEL CONTENT: sampled cards against what the projection derives from their source
 *     rows now ([[ReadModelContentAudit]]);
 *   - SHARE CARDS: sampled `web_movies.shareCard` pointers against the card directory
 *     ([[ShareCardAudit]]) — only where this worker has the directory. */
trait InvariantAuditWiring { self: WorkerWiring =>

  lazy val readModelContentAudit: RecheckedAudit =
    new RecheckedAudit("read-model-content", TaskType.AuditReadModelContent, taskQueue,
      workerMetrics.readModelContentAudit.forCountry(country.code), clock,
      sampleSize = configuration.readModelAuditSample(ReadModelAuditSample(50)))(
      // each card's check reads the latest title year once, as it starts (CLAUDE.md, "Read once")
      ReadModelContentAudit.differences(_, movieRepository, readModelRepository, ratingGate)(using services.evidence.LatestTitleYear.of(clock)))

  lazy val shareCardAudit: RecheckedAudit =
    new RecheckedAudit("share-card", TaskType.AuditShareCards, taskQueue,
      workerMetrics.shareCardAudit.forCountry(country.code), clock,
      sampleSize = configuration.shareCardAuditSample(ShareCardAuditSample(50)))(
      ShareCardAudit.check(_, readModelRepository, shareCardStore))

  lazy val auditHandlers: Seq[TaskHandler] =
    Seq(new RecheckedAuditHandler(TaskType.AuditReadModelContent, readModelContentAudit, () => readModelRepository.findAllMovieIdsChecked().answered)) ++
    Option.when(shareCardsEnabled)(
      new RecheckedAuditHandler(TaskType.AuditShareCards, shareCardAudit, () => ShareCardAudit.ids(readModelRepository)))

  /** Hourly each, the first well after boot so it never lands on the boot heal. */
  lazy val auditReapers: Seq[ClaimedEnqueueReaper] = managedResources.stoppingEach({
    def enqueue(taskType: TaskType, key: String): () => Enqueued =
      () => taskQueue.enqueued(taskType, key, submittedAt = clock.instant())
    Seq(new ClaimedEnqueueReaper("read-model-content-audit",
      enqueue(TaskType.AuditReadModelContent, "read-model-content-audit"), 1.hour, 20.minutes, scheduledRunStore, clock, ticks = ticks, threadPools = threadPools)) ++
    Option.when(shareCardsEnabled)(new ClaimedEnqueueReaper("share-card-audit",
      enqueue(TaskType.AuditShareCards, "share-card-audit"), 1.hour, 25.minutes, scheduledRunStore, clock, ticks = ticks, threadPools = threadPools))
  })
}
