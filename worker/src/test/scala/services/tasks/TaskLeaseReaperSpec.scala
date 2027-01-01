package services.tasks

import models.TaskType
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import tools.{ManualScheduler, MutableClock}

import java.time.{Duration, Instant}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.DurationInt

/** The pool-wide lease reap and the timed doorbell, stepped on a manual clock. Covers existing behaviour; no production
 *  change. */
class TaskLeaseReaperSpec extends AnyFlatSpec with Matchers {

  private val start = Instant.parse("2026-06-19T10:00:00Z")

  private final class Rig {
    val clock     = new MutableClock(start)
    val scheduler = new ManualScheduler(clock)
    val queue     = new InMemoryTaskQueue
    val rings     = new AtomicInteger(0)
    val reaper    = new TaskLeaseReaper(queue, TaskWorker.ReapInterval(30.seconds), clock, scheduler = scheduler)
    val ring: () => Unit = () => { val _ = rings.incrementAndGet() }
  }

  "the lease reaper" should "ring when a tick returned an expired lease to waiting, and stay quiet when none expired" in {
    val rig = new Rig
    val _   = rig.queue.enqueue(TaskType.ScrapeCinema, "kino", submittedAt = start)
    rig.queue.claim(WorkerId("crashed"), 10.seconds, start).isDefined shouldBe true
    rig.reaper.start(rig.ring)

    rig.clock.advanceSeconds(5)
    rig.scheduler.advance(Duration.ZERO)
    val quiet = rig.rings.get
    rig.scheduler.advance(Duration.ofSeconds(60))

    quiet shouldBe 0
    thePoint {
      rig.rings.get shouldBe 1
    }
  }

  "the timed doorbell" should "ring at once for a task claimable now and after the hold for a held one" in {
    val rig = new Rig

    rig.reaper.ringWhenClaimable(None, rig.ring)
    rig.rings.get shouldBe 1
    rig.reaper.ringWhenClaimable(Some(start.plusSeconds(20)), rig.ring)
    rig.rings.get shouldBe 1
    rig.scheduler.advance(Duration.ofSeconds(21))

    rig.rings.get shouldBe 2
  }

  it should "ring nothing, and not throw, for a hold set after the reaper stopped" in {
    val rig = new Rig
    rig.reaper.stop()

    rig.reaper.ringWhenClaimable(Some(start.plusSeconds(20)), rig.ring)

    thePoint {
      rig.rings.get shouldBe 0
    }
  }
}
