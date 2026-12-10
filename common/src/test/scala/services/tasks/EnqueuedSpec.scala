package services.tasks

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EnqueuedSpec extends AnyFlatSpec with Matchers {

  "Enqueued.upTo" should "stop asking once the cap is reached, handing each item the room left under it" in {
    val asked = scala.collection.mutable.ArrayBuffer.empty[(Int, Int)]
    val total = Enqueued.upTo(5, Iterator(2, 2, 2, 2)) { (adds, room) => asked += (adds -> room); Enqueued(adds.min(room), 0) }
    total shouldBe Enqueued(5, 0)
    asked.toSeq shouldBe Seq(2 -> 5, 2 -> 3, 2 -> 1)
  }

  it should "count failed enqueues without spending the cap on them, and end when the items do" in {
    Enqueued.upTo(2, Iterator("a", "b", "c"))((_, _) => Enqueued(0, 1)) shouldBe Enqueued(0, 3)
    Enqueued.upTo(2, Iterator.empty[String])((_, _) => Enqueued(1, 0)) shouldBe Enqueued.Zero
  }

  "Enqueued's notes" should "say a count only when there is one" in {
    Enqueued(2, 0).addedNote(n => s"added $n") shouldBe Some("added 2")
    Enqueued(0, 1).addedNote(n => s"added $n") shouldBe None
    Enqueued(0, 3).failedNote(n => s"failed $n") shouldBe Some("failed 3")
    Enqueued(2, 0).failedNote(n => s"failed $n") shouldBe None
  }
}
