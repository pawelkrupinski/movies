package tools

import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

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
}
