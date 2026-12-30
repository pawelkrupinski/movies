package services

import java.time.Instant

import models.TaskType
import org.mongodb.scala.MongoClient
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.config.{MongoEnvRegistryStore, RegisteredKnob}
import services.movies.MovieIndexes
import services.tasks.{BulkTaskResult, MongoBulkTaskResultStore, MongoTaskQueue, WorkerId}
import tools.{Env, LogCapture}

/**
 * The ERROR lines of stores that write to a Mongo which cannot be reached (port 1 refuses; the short selection timeout
 * keeps each op to ~200ms). Each is a failed write nobody would otherwise see: `WorkerErrorLogRate` / `WebErrorLogRate`
 * (infra/) count them, and the operator acts on the text, so the text is what is asserted.
 */
class MongoUnreachableErrorLogsSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private val client = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
  private val db     = client.getDatabase("unreachable")

  override protected def afterAll(): Unit = try client.close() finally super.afterAll()

  // WorkerErrorLogRate: a completed task whose row could not be deleted stays leased until it expires and then runs again.
  "MongoTaskQueue.complete" should "log the failed delete at ERROR with the task id" in {
    val lines = LogCapture.errorsThisThread("services.tasks.TaskLeases") {
      new MongoTaskQueue(Some(db), "tasks").complete("task-1", WorkerId("worker-1"))
    }
    lines.map(_.takeWhile(_ != ':')) shouldBe Seq("TaskQueue.complete(task-1) failed")
  }

  // WorkerErrorLogRate: the /tasks page keeps showing the previous run's line until the next run.
  "MongoBulkTaskResultStore.record" should "log the failed write at ERROR with the task type" in {
    val lines = LogCapture.errorsThisThread(classOf[MongoBulkTaskResultStore].getName) {
      new MongoBulkTaskResultStore(Some(db)).record(BulkTaskResult(TaskType.RefreshAllRt, Instant.EPOCH, succeeded = true, "done"))
    }
    lines.map(_.takeWhile(_ != ':')) shouldBe Seq(s"BulkTaskResultStore.record(${TaskType.RefreshAllRt.name}) failed")
  }

  // WorkerErrorLogRate: the /admin/config page shows a stale registry until a publish succeeds.
  "MongoEnvRegistryStore.publish" should "log the failed publish at ERROR with the app, and answer false" in {
    val knob = RegisteredKnob("worker", "KINOWO_X", Env.Kind.Int, Some("1"), Some("1"))
    val published = new java.util.concurrent.atomic.AtomicBoolean(true)
    val lines = LogCapture.errorsThisThread(classOf[MongoEnvRegistryStore].getName) {
      published.set(new MongoEnvRegistryStore(Some(db)).publish("worker", Seq(knob)))
    }
    published.get shouldBe false
    lines.map(_.takeWhile(_ != ':')) shouldBe Seq("EnvRegistryStore.publish(worker) failed")
  }

  // WorkerErrorLogRate / WebErrorLogRate: without its `key` index and backfill the movies cache's cold lookups scan.
  "MovieIndexes.open" should "log the failed key backfill at ERROR" in {
    val lines = LogCapture.errorsThisThread(MovieIndexes.getClass.getName.stripSuffix("$")) { MovieIndexes.open(db); () }
    lines.map(_.takeWhile(_ != ':')) should contain ("movies `key` index/backfill failed")
  }
}
