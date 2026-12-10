package services.sharecards

import java.time.Instant

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.tasks.EnqueueResult

import ShareCardBackfill.{Answer, BackfillState, Coverage, Sweep, Tracked}

/** The backfill's state steps, pure: what each event leaves of what the backfill remembers. */
class BackfillStateSpec extends AnyFlatSpec with Matchers {
  private val t0 = Instant.parse("2026-12-01T10:00:00Z")
  private def inputs(id: String) = ShareCardInputs(id, "pl", id, None, Nil, Seq("p"), None, None, None, None, None, None, "h")
  private def tracked(ids: String*) = ids.map(id => id -> Tracked(inputs(id), t0)).toMap
  private val swept = BackfillState.empty.swept(tracked("a", "b", "c"), Sweep(Set("a", "c"), Vector("a", "c"), List(inputs("b"))))

  "The empty state" should "owe a sweep, expect no card and publish no coverage" in {
    BackfillState.empty.sweepDue shouldBe true
    BackfillState.empty.hasBacklogWork shouldBe false
    BackfillState.empty.coverage shouldBe Coverage.NotSwept
  }

  "A sweep" should "replace what is tracked, clear the departures and the due mark, and open the gauge" in {
    val before = BackfillState.empty.retired("z", t0).projected("y", Tracked(inputs("y"), t0))
    val after  = before.swept(tracked("a", "b"), Sweep(Set("a"), Vector("a"), Nil))
    after.tracked.keySet shouldBe Set("a", "b")
    after.departed shouldBe empty
    after.sweepDue shouldBe false
    after.coverage shouldBe Coverage.Share(0.5)
  }

  "A prune pass" should "make a sweep due only when it is daily" in {
    swept.dueAfterPrune(PruneMode.Budget).sweepDue shouldBe false
    swept.dueAfterPrune(PruneMode.Daily).sweepDue shouldBe true
  }

  "A film retired" should "leave the tracked and uncovered films and be remembered as departed" in {
    val after = swept.retired("a", t0.plusSeconds(1))
    after.tracked.keySet shouldBe Set("b", "c")
    after.uncovered shouldBe Set("c")
    after.departed shouldBe Map("a" -> t0.plusSeconds(1))
    after.coverage shouldBe Coverage.Share(0.5)
  }

  "A film re-checked" should "be uncovered exactly while its card is off the disk" in {
    swept.covering("a", onDisk = Some("v")).uncovered shouldBe Set("c")
    swept.covering("b", onDisk = None).uncovered shouldBe Set("a", "b", "c")
  }

  "The gauge" should "be withdrawn when no film is tracked after a sweep" in {
    swept.retired("a", t0).retired("b", t0).retired("c", t0).coverage shouldBe Coverage.NoneOnScreen
  }

  "The pending films" should "come off in order, only while there is room" in {
    val (afterFirst, first) = swept.nextPending(room = 2)
    first shouldBe Some("a")
    afterFirst.pending shouldBe Vector("c")
    swept.nextPending(room = 0) shouldBe ((swept, None))
    BackfillState.empty.nextPending(room = 5) shouldBe ((BackfillState.empty, None))
  }

  "The posterless films" should "retry only as many as fit the room and keep the rest, dropping those no longer lacking" in {
    val state          = swept.copy(posterless = List(inputs("a"), inputs("b"), inputs("c")))
    val (after, retry) = state.retrying(lacking = List(inputs("a"), inputs("c")), room = 1)
    retry shouldBe List(inputs("a"))
    after.posterless shouldBe List(inputs("c"))
    state.retrying(List(inputs("a")), room = -3)._2 shouldBe empty
  }

  "What the queue answered" should "say whether to look again and whether a render was enqueued" in {
    Answer.of(None) shouldBe Answer.Recheck
    Answer.of(Some(EnqueueResult.Added)) shouldBe Answer.Enqueued
    Answer.Recheck.recheck shouldBe true
    Answer.Enqueued.enqueued shouldBe 1
    Answer.Recheck.enqueued shouldBe 0
  }
}
