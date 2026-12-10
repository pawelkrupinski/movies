package services.movies

import java.time.Instant
import java.util.concurrent.{CyclicBarrier, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.duration.DurationInt

import models.{FilmId, MovieRecord, StoredMovieRecord}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{ChangeStreamLiveness, ManualScheduler, MutableClock, ReadOutcome, SpecClock, SpecTimeouts}

/**
 * A film's pending re-read is created and ridden inside `ConcurrentHashMap.compute`, which may hold a bin lock: the
 * liveness open (an effect that reads a clock) must happen after it, with the instant `request` read once, and must
 * stay correct against the close drain that can finish the entry first. Deterministic: a barrier starts the racers
 * together, a manual scheduler holds the debounce, and the outcomes asserted do not depend on who wins.
 */
class MovieChangeApplyRideSpec extends AnyFlatSpec with Matchers {

  private final class Rig {
    val livenessClock = new MutableClock(Instant.EPOCH)
    val liveness      = ChangeStreamLiveness.opened(livenessClock)
    val clock         = new MutableClock(Instant.EPOCH)
    val scheduler     = new ManualScheduler(clock)
    val apply = new MovieChangeApply(
      fanout              = new ChangeStreamFanout[MovieChangeApply.Delivery, MovieChangeApply.VenueDelivery]("ride-spec"),
      reread              = id => ReadOutcome.Answered(StoredMovieRecord(id.value, None, MovieRecord(), id = id)),
      fence               = new FilmWriteFence(),
      liveness            = liveness,
      changeStreamMetrics = ChangeStreamMetrics.noop,
      changeDemandWindow  = ChangeStreamDemand.DefaultWindow,
      clock               = clock,
      rereadRetryMillis   = 20L,
      debounce            = Some(MovieChangeStream.Debounce(quiet = 30.seconds, cap = 2.minutes)),
      readVenues          = None,
      debounceScheduler   = () => scheduler,
      retryScheduler      = () => new ManualScheduler(clock))
    val demand = new ChangeStreamDemand(ChangeStreamDemand.DefaultWindow)
    def request(film: String, ack: () => Unit): Boolean =
      apply.request(FilmId(film), MovieChangeApply.Delivered(ChangeStreamLiveness.Movies, demand, ack), debounced = true, now = clock.instant().toEpochMilli)
  }

  "request" should "open the liveness record from the instant it read, never reading a clock inside the map's compute" in {
    val rig = new Rig
    val before = rig.livenessClock.readCount
    rig.request("f", () => ()) shouldBe true
    rig.livenessClock.readCount shouldBe before
    rig.liveness.appliedThrough(rig.liveness.lastTicket) shouldBe false // the held re-read is open
    rig.apply.drainForClose()
  }

  it should "schedule the event by its arrival, the cursor's one clock read, never reading the clock again" in {
    val rig     = new Rig
    val arrived = rig.liveness.delivered(ChangeStreamLiveness.Movies)
    val before  = rig.clock.readCount
    rig.apply.request(FilmId("f"), MovieChangeApply.Delivered(ChangeStreamLiveness.Movies, rig.demand, () => ()), debounced = true, now = arrived.toEpochMilli) shouldBe true
    rig.clock.readCount shouldBe before + 1 // the debounce timer's own, arming the wait: the request read none
    rig.scheduler.pendingDueMillis.map(_ - rig.clock.millis()) shouldBe Seq(30.seconds.toMillis) // the quiet, from the arrival
    rig.apply.drainForClose()
  }

  "two events racing to open one film, then the close drain" should "open one re-read, run both acks, and leave nothing open" in {
    val rig     = new Rig
    val acks    = new AtomicInteger(0)
    val barrier = new CyclicBarrier(2)
    val pool    = Executors.newFixedThreadPool(2)
    try {
      val racers = (1 to 2).map(_ => pool.submit(() => { barrier.await(); rig.request("f", () => { acks.incrementAndGet(); () }) }))
      val opened = racers.map(_.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS))
      opened.count(identity) shouldBe 1
      rig.apply.held shouldBe 1
      rig.apply.drainForClose()
      acks.get() shouldBe 2
      rig.liveness.appliedThrough(rig.liveness.lastTicket) shouldBe true
    } finally pool.shutdownNow()
  }

  "RereadTicket" should "close the record whether the re-read finishes before or after it is opened" in {
    val liveness = ChangeStreamLiveness.opened(SpecClock.Pinned)
    val late     = new MovieChangeApply.RereadTicket(liveness)
    late.finish()                                   // the apply won the race to the entry
    late.open(SpecClock.Pinned.instant())
    liveness.appliedThrough(liveness.lastTicket) shouldBe true
    val ordinary = new MovieChangeApply.RereadTicket(liveness)
    ordinary.open(SpecClock.Pinned.instant())
    liveness.appliedThrough(liveness.lastTicket) shouldBe false
    ordinary.finish()
    ordinary.finish()                               // idempotent
    liveness.appliedThrough(liveness.lastTicket) shouldBe true
  }
}
