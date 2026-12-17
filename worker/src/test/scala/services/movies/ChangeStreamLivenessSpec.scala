package services.movies

import tools.ChangeStreamLiveness

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.StreamApplyWait

import scala.concurrent.duration.FiniteDuration
import scala.concurrent.duration._
import tools.ThePoint.thePoint

/**
 * The hand-off watermark a prune sweep's heal verdict waits on (`StreamApplyWait.await`):
 * every event handed to the apply thread up to a ticket has run, across all three cursors — and an
 * event handed off AFTER the mark does not hold the wait, or a busy stream would hold it every time.
 */
class ChangeStreamLivenessSpec extends AnyFlatSpec with Matchers {

  // CLAUDE.md, "No IO at construction": building one reads no clock -- its open instant is handed in, `opened` stamps it.
  "a ChangeStreamLiveness" should "age a never-delivered cursor from the open instant it was built with, which `opened` stamps from its sequence" in {
    val clock    = new tools.MutableClock(java.time.Instant.parse("2026-12-09T10:00:00Z"))
    val sequence = new tools.MonotonicStampSequence(clock)
    val built    = new ChangeStreamLiveness(clock, sequence, java.time.Instant.EPOCH)
    thePoint {
      built.lastDeliveredOrOpened(ChangeStreamLiveness.Movies) shouldBe java.time.Instant.EPOCH
      ChangeStreamLiveness.opened(clock, Some(sequence)).openedAt should be > java.time.Instant.parse("2026-12-09T09:59:59Z")
    }
  }

  "appliedThrough" should "hold until every event handed off up to the mark has been applied, on any cursor" in {
    val liveness = ChangeStreamLiveness.opened(tools.SpecClock.Pinned)
    liveness.appliedThrough(liveness.lastTicket) shouldBe true               // nothing ever handed off
    val slot   = liveness.queued(ChangeStreamLiveness.Slots)
    val movies = liveness.queued(ChangeStreamLiveness.Movies)
    val mark   = liveness.lastTicket
    val later  = liveness.queued(ChangeStreamLiveness.Screenings)          // handed off after the mark

    liveness.appliedThrough(mark) shouldBe false
    liveness.applied(ChangeStreamLiveness.Movies, movies)
    liveness.appliedThrough(mark) shouldBe false                            // the slot event still waits
    liveness.applied(ChangeStreamLiveness.Slots, slot)
    thePoint {
      withClue("an event handed off after the mark must not hold it: ") { liveness.appliedThrough(mark) shouldBe true }
      liveness.appliedThrough(later) shouldBe false
    }
  }

  "awaitStreamApplied" should "not wait at all when no cursor ever subscribed" in {
    val started = System.nanoTime()
    StreamApplyWait.await(ChangeStreamLiveness.opened(tools.SpecClock.Pinned), tools.Sleep.Blocking, grace = 10.seconds, timeout = 10.seconds)
    thePoint {
      (System.nanoTime() - started).nanos should be < 5.seconds
    }
  }

  it should "give up at its timeout on an apply that never runs, rather than hold the sweep" in {
    val liveness = ChangeStreamLiveness.opened(tools.SpecClock.Pinned)
    liveness.watching(ChangeStreamLiveness.Movies)
    liveness.queued(ChangeStreamLiveness.Movies)                             // never applied
    val started = System.nanoTime()
    StreamApplyWait.await(liveness, tools.Sleep.Blocking, grace = Duration.Zero, timeout = 200.millis)
    thePoint {
      (System.nanoTime() - started).nanos should (be >= 200.millis and be < 5.seconds)
    }
  }

  it should "wait on the sleep it is handed, so a spec's sleep that waits nothing still ends the wait" in {
    val liveness = ChangeStreamLiveness.opened(tools.SpecClock.Pinned)
    liveness.watching(ChangeStreamLiveness.Movies)
    liveness.queued(ChangeStreamLiveness.Movies)                             // never applied
    val slept = scala.collection.mutable.ListBuffer.empty[FiniteDuration]
    StreamApplyWait.await(liveness, slept += _, grace = 3.seconds, timeout = 200.millis)
    thePoint {
      slept.toList shouldBe (3.seconds :: List.fill(4)(50.millis))            // the grace, then the timeout's polls
    }
  }

  it should "wait past the longest a debounce holds a film's re-read, so a held film is not called a miss" in {
    thePoint {
      StreamApplyWait.InFlightApplyTimeout should be > MovieChangeStream.Debounce.Worker.cap
    }
  }

  "appliedThrough" should "hold for a re-read opened up to the mark until it is over, held by a debounce or not" in {
    val liveness = ChangeStreamLiveness.opened(tools.SpecClock.Pinned)
    val held     = liveness.reread(tools.SpecClock.Pinned.instant())
    val mark     = liveness.lastTicket
    liveness.appliedThrough(mark) shouldBe false
    liveness.pendingApplies(ChangeStreamLiveness.Slots) shouldBe 0          // a hold is not apply lag
    liveness.finished(held)
    thePoint {
      liveness.appliedThrough(mark) shouldBe true
    }
  }
}
