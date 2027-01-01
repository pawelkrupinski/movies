package services.tasks

import models.TaskType
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{ScanOutcome, StoreReader, StoreWriter}

import java.time.Instant

/** The operator page's last-run line is diagnostics: rows that cannot be read or written cost a stale line, never the run. */
class KeyedBulkTaskResultStoreFailureSpec extends AnyFlatSpec with Matchers {

  private val broken = new KeyedBulkTaskResultStore(new StoreReader[String, BulkTaskResult] with StoreWriter[String, BulkTaskResult] {
    def get(key: String): Option[BulkTaskResult] = throw new IllegalStateException("store down")
    def getAll(keys: Seq[String]): Map[String, BulkTaskResult] = throw new IllegalStateException("store down")
    def scan(each: Seq[(String, BulkTaskResult)] => Unit): ScanOutcome = throw new IllegalStateException("store down")
    def put(key: String, value: BulkTaskResult): Unit = throw new IllegalStateException("store down")
    def delete(key: String): Boolean = throw new IllegalStateException("store down")
  })

  "A bulk result store over rows that cannot be reached" should "record nothing, quietly, and answer no last runs" in {
    noException should be thrownBy broken.record(BulkTaskResult(TaskType.RefreshAllImdb, Instant.parse("2026-07-12T10:00:00Z"), succeeded = true, "done"))
    broken.latest() shouldBe Map.empty
  }
}
