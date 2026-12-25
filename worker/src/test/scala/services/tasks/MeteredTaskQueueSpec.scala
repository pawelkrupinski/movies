package services.tasks

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import models.TaskType

import java.time.Instant
import scala.concurrent.duration.FiniteDuration
import models.EnqueueResult

/** The decorator must meter the real enqueue outcome: a fresh task as `added`,
 *  a collapse onto an active dup as `deduped`. */
class MeteredTaskQueueSpec extends AnyFlatSpec with Matchers {

  private val now = Instant.parse("2026-06-19T10:00:00Z")

  "MeteredTaskQueue" should "record added vs deduped enqueues" in {
    val series        = new WorkerTaskMetrics.Series(poolSize = 4, countryCodes = Seq("pl"), registry = new io.prometheus.metrics.model.registry.PrometheusRegistry())
    val metrics       = new TaskPipelineBinder("pl", series.tasks)
    val queue: TaskQueue = new MeteredTaskQueue(new InMemoryTaskQueue, metrics)

    queue.enqueue(TaskType.ImdbRating, "film|2026", submittedAt = _root_.tools.SpecClock.Pinned.instant())        // added
    queue.enqueue(TaskType.ImdbRating, "film|2026", submittedAt = _root_.tools.SpecClock.Pinned.instant())        // dup of the active one → deduped

    val out = series.scrape(Seq(WorkerTaskMetrics.CountryQueueSample("pl", QueueSnapshot(Map.empty, Nil),
      tools.ChangeStreamLiveness.unwatched(_root_.tools.SpecClock.Pinned))), now)
    out should include ("""kinowo_worker_tasks_enqueued_total{country="pl",result="added",task_type="ImdbRating"} 1""")
    out should include ("""kinowo_worker_tasks_enqueued_total{country="pl",result="deduped",task_type="ImdbRating"} 1""")
  }

  // A write the queue could not make is neither added nor deduped: it is the one enqueue
  // outcome where the task is NOT in hand, and this series is where that shows.
  it should "record an enqueue the queue failed to make as `failed`" in {
    val series        = new WorkerTaskMetrics.Series(poolSize = 4, countryCodes = Seq("pl"), registry = new io.prometheus.metrics.model.registry.PrometheusRegistry())
    val metrics       = new TaskPipelineBinder("pl", series.tasks)
    val failing = new InMemoryTaskQueue {
      override def enqueue(taskType: TaskType, dedupKey: String, payload: Map[String, String], submittedAt: Instant, notBefore: Option[Instant], claimAhead: FiniteDuration): EnqueueResult =
        EnqueueResult.Failed("mongo down")
    }
    val queue: TaskQueue = new MeteredTaskQueue(failing, metrics)

    queue.enqueue(TaskType.ImdbRating, "film|2026", submittedAt = _root_.tools.SpecClock.Pinned.instant()) shouldBe EnqueueResult.Failed("mongo down")

    val out = series.scrape(Seq(WorkerTaskMetrics.CountryQueueSample("pl", QueueSnapshot(Map.empty, Nil),
      tools.ChangeStreamLiveness.unwatched(_root_.tools.SpecClock.Pinned))), now)
    out should include ("""kinowo_worker_tasks_enqueued_total{country="pl",result="failed",task_type="ImdbRating"} 1""")
  }
}
