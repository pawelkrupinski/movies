package services.tasks

import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.atomic.AtomicBoolean
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.schedule.InMemoryScheduledRunStore
import tools.{LogCapture, ManualScheduler, MutableClock, RecordingTickRecorder, TickRecorder, TickRun}

import java.time.{Duration, Instant}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*

class ClaimedPeriodicTaskSpec extends AnyFlatSpec with Matchers {

  /** What `task` logs run for `elapsed` from its start to its stop. */
  private def loggedOver(elapsed: Duration, task: ClaimedPeriodicTask, scheduler: ManualScheduler) =
    LogCapture.capture(classOf[ClaimedPeriodicTask].getName) {
      task.start()
      scheduler.advance(elapsed)
      task.stop()
    }

  // Every scheduler wrapped its tick in a bare `Try`, so a task failing on every run kept being
  // scheduled and said nothing — indistinguishable in the logs from one with nothing to do.
  "A periodic task whose run throws" should "log the failure and keep its schedule" in {
    val runs  = new AtomicInteger
    val clock = new MutableClock(Instant.parse("2026-09-26T10:00:00Z"))
    val scheduler = new ManualScheduler(clock)
    val task = new ClaimedPeriodicTask("failing-job", () => { runs.incrementAndGet(); throw new IllegalStateException("store unreadable") },
      20.millis, 0.millis, new InMemoryScheduledRunStore, clock, TickRecorder.Unrecorded, tools.SpecThreadPools.scheduling(scheduler))
    val logged = loggedOver(Duration.ofMillis(20), task, scheduler) // the first run, then one interval on: the second
    runs.get() shouldBe 2
    logged.map(_.getFormattedMessage).filter(_.contains("failing-job tick failed")) should not be empty
    logged.exists(e => e.getFormattedMessage.contains("store unreadable")) shouldBe true
  }

  // The next run's delay was read outside the logged tick: an interval that threw ended the
  // schedule for good, silently. It keeps the last delay and says why.
  "A periodic task whose interval cannot be read" should "keep its schedule on the delay it had, at least the minimum, and log why" in {
    val runs      = new AtomicInteger
    val clock     = new MutableClock(Instant.parse("2026-09-26T10:00:00Z"))
    val scheduler = new ManualScheduler(clock)
    val broken = new AtomicBoolean(false)
    // Unreadable once, right after the first run: the read that picks the next run's delay.
    def interval: FiniteDuration = if (broken.get) { broken.set(false); throw new IllegalStateException("config unreadable") } else 20.millis
    val task = new ClaimedPeriodicTask("unread-interval", () => { if (runs.incrementAndGet() == 1) broken.set(true); TickRun.Completed },
      interval, 20.millis, new InMemoryScheduledRunStore, clock, TickRecorder.Unrecorded, tools.SpecThreadPools.scheduling(scheduler))
    val logged = loggedOver(Duration.ofMillis(20 + tools.PeriodicLoop.MinimumFallbackDelay.toMillis), task, scheduler)
    runs.get() should be >= 2
    logged.exists(_.getFormattedMessage.contains("config unreadable")) shouldBe true
  }

  // The fallback was the last delay, which on the first tick is the initial delay: a zero one re-ran
  // the tick back to back, forever, while the interval stayed unreadable. It is floored.
  it should "not re-run back to back when its initial delay was zero" in {
    val clock     = new MutableClock(Instant.parse("2026-09-26T10:00:00Z"))
    val scheduler = new ManualScheduler(clock)
    val reads     = new AtomicInteger
    val broken = new AtomicBoolean(false)
    // Readable again after 100 broken reads, so a spinning schedule ends and the count shows it.
    def interval: FiniteDuration =
      if (!broken.get) 1.hour
      else if (reads.incrementAndGet() >= 100) 1.hour
      else throw new IllegalStateException("config unreadable")
    val task = new ClaimedPeriodicTask("zero-initial-delay", () => TickRun.Completed, interval, 0.millis, new InMemoryScheduledRunStore, clock, TickRecorder.Unrecorded, tools.SpecThreadPools.scheduling(scheduler))
    LogCapture.capture(classOf[ClaimedPeriodicTask].getName) {
      task.start()
      broken.set(true)
      scheduler.advance(Duration.ofMillis(tools.PeriodicLoop.MinimumFallbackDelay.toMillis - 1))
      task.stop()
    }
    reads.get() shouldBe 2 // the first tick's claim and its next delay, then nothing for a minute
  }

  // The pulse `ScheduledTickStale` reads: armed with its first run's due time, stamped after every
  // run that returned, never after one that threw -- a task failing every run has stopped running.
  "A periodic task" should "tell its tick recorder when it is armed and after each run that returned" in {
    val clock     = new MutableClock(Instant.parse("2026-09-26T10:00:00Z"))
    val scheduler = new ManualScheduler(clock)
    val events    = new java.util.concurrent.ConcurrentLinkedQueue[String]
    val ticks = new TickRecorder {
      def started(tick: String, interval: FiniteDuration, firstRunIn: FiniteDuration): Unit =
        events.add(s"started $tick every ${interval.toMillis}ms, first in ${firstRunIn.toMillis}ms")
      def completed(tick: String, interval: FiniteDuration, at: Instant): Unit = events.add(s"completed $tick every ${interval.toMillis}ms")
      def now(): Instant = clock.instant()
    }
    val runs = new AtomicInteger
    val task = new ClaimedPeriodicTask("recorded-job", () => { if (runs.incrementAndGet() == 2) throw new IllegalStateException("boom"); TickRun.Completed },
      20.millis, 5.millis, new InMemoryScheduledRunStore, clock, ticks, tools.SpecThreadPools.scheduling(scheduler))
    LogCapture.capture(classOf[ClaimedPeriodicTask].getName) {
      task.start()
      scheduler.advance(Duration.ofMillis(5 + 20 + 20)) // three runs: fine, throws, fine
      task.stop()
    }
    runs.get() shouldBe 3
    import scala.jdk.CollectionConverters.*
    events.asScala.toList shouldBe List(
      "started recorded-job every 20ms, first in 5ms", "completed recorded-job every 20ms", "completed recorded-job every 20ms")
  }

  // A run that caught its own failure (an incomplete corpus read, a failed TMDB minute, a failed enqueue) returned
  // like any other and counted as completed, so the sweeps on this schedule could never go stale.
  "A periodic task whose run ended incomplete" should "not complete its tick" in {
    val clock     = new MutableClock(Instant.parse("2026-09-26T10:00:00Z"))
    val scheduler = new ManualScheduler(clock)
    val ticks     = new RecordingTickRecorder
    val outcome = new AtomicReference[TickRun](TickRun.Incomplete)
    val task = new ClaimedPeriodicTask("incomplete-job", () => outcome.get, 20.millis, 5.millis, new InMemoryScheduledRunStore, clock,
      ticks, tools.SpecThreadPools.scheduling(scheduler))
    task.start()
    scheduler.advance(Duration.ofMillis(5))
    ticks.completedRuns shouldBe empty
    outcome.set(TickRun.Completed)
    scheduler.advance(Duration.ofMillis(20))
    task.stop()
    ticks.completedRuns.map(_._1) shouldBe Seq("incomplete-job")
  }
}
