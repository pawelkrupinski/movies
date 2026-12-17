package services.sharecards

import models.CardId

import java.time.Instant

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import models.EnqueueResult

import ShareCardBackfill.{Answer, BackfillState, Coverage, Sweep, Tracked}
import tools.ThePoint.thePoint

/** The backfill's state steps, pure: what each event leaves of what the backfill remembers. */
class BackfillStateSpec extends AnyFlatSpec with Matchers {
  private val t0 = Instant.parse("2026-12-01T10:00:00Z")
  private def inputs(id: String) = ShareCardInputs(CardId(id), "pl", id, None, Nil, Seq("p"), None, None, None, None, None, None, "h")
  private def tracked(ids: String*) = ids.map(id => CardId(id) -> Tracked(inputs(id), t0)).toMap
  private val swept = BackfillState.empty.swept(tracked("a", "b", "c"), Sweep(Set(CardId("a"), CardId("c")), Vector(CardId("a"), CardId("c")), List(inputs("b"))))

  "The empty state" should "owe a sweep, expect no card and publish no coverage" in {
    thePoint {
      BackfillState.empty.sweepDue shouldBe true
      BackfillState.empty.hasBacklogWork shouldBe false
      BackfillState.empty.coverage shouldBe Coverage.NotSwept
    }
  }

  "A sweep" should "replace what is tracked, clear the departures and the due mark, and open the gauge" in {
    val before = BackfillState.empty.retired(CardId("z"), t0).projected(CardId("y"), Tracked(inputs("y"), t0))
    val after  = before.swept(tracked("a", "b"), Sweep(Set(CardId("a")), Vector(CardId("a")), Nil))
    thePoint {
      after.tracked.keySet shouldBe Set(CardId("a"), CardId("b"))
      after.departed shouldBe empty
      after.sweepDue shouldBe false
      after.coverage shouldBe Coverage.Share(0.5)
    }
  }

  "A prune pass" should "make a sweep due only when it is daily" in {
    thePoint {
      swept.dueAfterPrune(PruneMode.Budget).sweepDue shouldBe false
      swept.dueAfterPrune(PruneMode.Daily).sweepDue shouldBe true
    }
  }

  "A film retired" should "leave the tracked and uncovered films and be remembered as departed" in {
    val after = swept.retired(CardId("a"), t0.plusSeconds(1))
    thePoint {
      after.tracked.keySet shouldBe Set(CardId("b"), CardId("c"))
      after.uncovered shouldBe Set(CardId("c"))
      after.departed shouldBe Map(CardId("a") -> t0.plusSeconds(1))
      after.coverage shouldBe Coverage.Share(0.5)
    }
  }

  "A film re-checked" should "be uncovered exactly while its card is off the disk" in {
    thePoint {
      swept.covering(CardId("a"), onDisk = Some("v")).uncovered shouldBe Set(CardId("c"))
      swept.covering(CardId("b"), onDisk = None).uncovered shouldBe Set(CardId("a"), CardId("b"), CardId("c"))
    }
  }

  "The gauge" should "be withdrawn when no film is tracked after a sweep" in {
    thePoint {
      swept.retired(CardId("a"), t0).retired(CardId("b"), t0).retired(CardId("c"), t0).coverage shouldBe Coverage.NoneOnScreen
    }
  }

  "The pending films" should "come off in order, only while there is room" in {
    val (afterFirst, first) = swept.nextPending(room = 2)
    thePoint {
      first shouldBe Some(CardId("a"))
      afterFirst.pending shouldBe Vector(CardId("c"))
      swept.nextPending(room = 0) shouldBe ((swept, None))
      BackfillState.empty.nextPending(room = 5) shouldBe ((BackfillState.empty, None))
    }
  }

  "The posterless films" should "retry only as many as fit the room and keep the rest, dropping those no longer lacking" in {
    val state          = swept.copy(posterless = List(inputs("a"), inputs("b"), inputs("c")))
    val (after, retry) = state.retrying(lacking = List(inputs("a"), inputs("c")), room = 1)
    thePoint {
      retry shouldBe List(inputs("a"))
      after.posterless shouldBe List(inputs("c"))
      state.retrying(List(inputs("a")), room = -3)._2 shouldBe empty
    }
  }

  "What the queue answered" should "say whether to look again and whether a render was enqueued" in {
    thePoint {
      Answer.of(None) shouldBe Answer.Recheck
      Answer.of(Some(EnqueueResult.Added)) shouldBe Answer.Enqueued
      Answer.Recheck.recheck shouldBe true
      Answer.Enqueued.enqueued shouldBe 1
      Answer.Recheck.enqueued shouldBe 0
    }
  }
}
