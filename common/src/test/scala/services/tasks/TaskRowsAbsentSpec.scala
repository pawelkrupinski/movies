package services.tasks

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The rows of a queue with no database: it holds nothing, so every read is empty and every write changes none. */
class TaskRowsAbsentSpec extends AnyFlatSpec with Matchers {

  "TaskRows.absent" should "claim, count and list nothing, and change no row" in {
    val rows   = TaskRows.absent
    val any    = TaskRowMatch()
    val change = TaskRowChange(TaskState.Waiting, lease = None)
    rows.claimOldest(any, change) shouldBe None
    rows.updateAll(any, change) shouldBe 0
    rows.countByState(any) shouldBe Map.empty
    rows.oldest(any, 10) shouldBe Nil
    noException should be thrownBy { rows.updateOne(any, change); rows.deleteOne(any) }
  }
}
