package modules.wiring

import tools.SpecTimeouts

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.Stopwatch

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.duration.*

class BootStepsSpec extends AnyFlatSpec with Matchers {

  /** A clock the spec advances by hand. */
  private final class Ticks { val now = new AtomicLong(); def advance(by: FiniteDuration): Unit = { now.addAndGet(by.toNanos); () } }

  "a boot" should "time each step and name the slowest first in its summary" in {
    val ticks = new Ticks
    val boot  = new BootSteps("us", new Stopwatch(() => ticks.now.get))
    boot.step("mongo")(ticks.advance(1.second))
    boot.step("movie cache hydrate")(ticks.advance(24.seconds))
    boot.step("task worker")(ticks.advance(500.millis))
    boot.summary shouldBe "[us] boot steps took 25.5s: movie cache hydrate 24.0s, mongo 1.0s, task worker 0.5s"
  }

  it should "run a background step without holding the boot up" in {
    val boot     = new BootSteps("us", _root_.tools.SpecStopwatch.Frozen)
    val release  = new CountDownLatch(1)
    val finished = new CountDownLatch(1)
    val pool     = _root_.tools.DaemonExecutors.singleThreadExecutor("boot-spec", 1)
    val step     = boot.inBackground(pool, "read-model projector") { release.await(); finished.countDown() }
    // The boot moved on while the step is still waiting.
    boot.step("movie cache hydrate")(())
    finished.getCount shouldBe 1L
    release.countDown()
    finished.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    step.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
    pool.shutdown()
  }

  it should "keep a failing background step from taking the boot down" in {
    val boot   = new BootSteps("us", _root_.tools.SpecStopwatch.Frozen)
    val pool   = _root_.tools.DaemonExecutors.singleThreadExecutor("boot-spec", 1)
    // ERROR: a background boot step died and its work (the projector's seed) never ran -- someone must act.
    val errors = _root_.tools.LogCapture.errors(classOf[BootSteps].getName) {
      val step = boot.inBackground(pool, "read-model projector")(throw new IllegalStateException("seed failed"))
      step.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
      step.isCompletedExceptionally shouldBe false
    }
    errors shouldBe Seq("[us] boot step read-model projector (background) failed: seed failed")
    pool.shutdown()
    boot.step("task worker")(42) shouldBe 42
  }
}
