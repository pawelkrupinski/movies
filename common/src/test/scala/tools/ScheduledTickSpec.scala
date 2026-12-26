package tools

import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*

/** What the debug ticker, the copied-feed seed and the uptime monitor's init steps rely on: a tick that throws is
 *  logged and the schedule goes on (a bare throw cancels a fixed-delay task for good). */
class ScheduledTickSpec extends AnyFlatSpec with Matchers {
  private val logger = play.api.Logger("ScheduledTickSpec")

  "ScheduledTick.logged" should "keep a fixed-delay schedule running after a tick throws" in {
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    try {
      val runs     = new AtomicInteger
      val thirdRun = new CountDownLatch(1)
      scheduler.scheduleWithFixedDelay(() => ScheduledTick.logged("test tick", logger) {
        if (runs.incrementAndGet() == 1) throw new IllegalStateException("first tick fails")
        if (runs.get == 3) thirdRun.countDown()
      }, 0, 1, TimeUnit.MILLISECONDS)
      thirdRun.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    } finally scheduler.shutdownNow()
  }

  it should "let the same throw cancel an unwrapped schedule (what the wrap prevents)" in {
    val scheduler = Executors.newSingleThreadScheduledExecutor()
    try {
      val runs   = new AtomicInteger
      val future = scheduler.scheduleWithFixedDelay(() => { runs.incrementAndGet(); throw new IllegalStateException("fails") }, 0, 1, TimeUnit.MILLISECONDS)
      an[java.util.concurrent.ExecutionException] should be thrownBy future.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
      runs.get shouldBe 1
    } finally scheduler.shutdownNow()
  }

  it should "log a failing tick at error, naming the tick and the failure" in {
    val events = LogCapture.thisThread("ScheduledTickSpec")(ScheduledTick.logged("test tick", logger)(throw new IllegalStateException("boom")))
    events.map(e => (e.getLevel.toString, e.getFormattedMessage)) shouldBe Seq(("ERROR", "test tick tick failed: java.lang.IllegalStateException: boom"))
  }

  "ScheduledTick.recorded" should "record a completion, stamped with the recorder's own instant, when the run returns" in {
    val ticks = new RecordingTickRecorder
    ScheduledTick.recorded("rec tick", 5.seconds, logger, ticks)("done")
    ticks.completedRuns shouldBe Seq("rec tick" -> 5.seconds)
    ticks.completedAt shouldBe Seq(java.time.Instant.EPOCH)
  }

  it should "record nothing for a run that says it was incomplete" in {
    val ticks = new RecordingTickRecorder
    ScheduledTick.recorded("rec tick", 5.seconds, logger, ticks)(TickRun.Incomplete)
    ticks.completedRuns shouldBe Nil
  }

  it should "log a throw at error, record nothing, and not throw" in {
    val ticks  = new RecordingTickRecorder
    val events = LogCapture.thisThread("ScheduledTickSpec")(ScheduledTick.recorded("rec tick", 5.seconds, logger, ticks)(throw new IllegalStateException("boom")))
    events.map(e => (e.getLevel.toString, e.getFormattedMessage)) shouldBe Seq(("ERROR", "rec tick tick failed: java.lang.IllegalStateException: boom"))
    ticks.completedRuns shouldBe Nil
  }
}
