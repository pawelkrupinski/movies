package tools

import java.time.Duration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

class RepeatedFailureLogSpec extends AnyFlatSpec with Matchers {

  /** A log over a stopwatch the spec holds still, on a logger of its own. */
  private final class Rig(settings: RepeatedFailureLog.Settings = RepeatedFailureLog.Settings(relogEvery = Duration.ofHours(1))) {
    val log = new RepeatedFailureLog(play.api.Logger("RepeatedFailureLogSpec"), settings, new Stopwatch(() => 0L))
  }

  "a recovery" should "stop tracking the key it clears, and a key that never failed is never tracked" in {
    val rig = new Rig
    rig.log.cleared("never", "answered")
    rig.log.tracked shouldBe 0
    rig.log.failed("k", "boom")
    rig.log.failed("k", "boom")
    rig.log.tracked shouldBe 1
    rig.log.cleared("k", "answered")
    rig.log.cleared("k", "answered")
    rig.log.tracked shouldBe 0
  }

  "the tracked keys" should "be bounded, the least recently asked evicted first" in {
    val rig = new Rig(RepeatedFailureLog.Settings(maxEntries = 2))
    rig.log.failed("a", "boom"); rig.log.failed("a", "boom")
    rig.log.failed("b", "boom")
    rig.log.failed("a", "boom")               // a was asked after b: b is the eldest now
    rig.log.tracked shouldBe 2
    rig.log.failed("c", "boom")               // evicts b, which held back nothing
    rig.log.tracked shouldBe 2
    rig.log.failed("d", "boom")               // evicts a
    thePoint {
      rig.log.tracked shouldBe 2
    }
  }

  it should "hold exactly maxEntries keys without evicting any" in {
    val rig = new Rig(RepeatedFailureLog.Settings(maxEntries = 2))
    rig.log.failed("a", "boom"); rig.log.failed("a", "boom")
    rig.log.failed("b", "boom")
    rig.log.tracked shouldBe 2
    rig.log.failed("a", "boom")
    thePoint {
      rig.log.tracked shouldBe 2
    }
  }

  "the settings" should "refuse no room for a key and accept one" in {
    the[IllegalArgumentException] thrownBy RepeatedFailureLog.Settings(maxEntries = 0) should have message
      "requirement failed: maxEntries must be positive"
    RepeatedFailureLog.Settings(maxEntries = 1).maxEntries shouldBe 1
  }

  /** A log over a stopwatch the spec advances, on a logger of its own whose lines the spec reads. */
  private final class Timed(relogEvery: Duration = Duration.ofHours(1), maxEntries: Int = 16384) {
    val name  = s"RepeatedFailureLogSpec.${java.util.UUID.randomUUID()}"
    val ticks = new java.util.concurrent.atomic.AtomicLong(0L)
    val log   = new RepeatedFailureLog(play.api.Logger(name), RepeatedFailureLog.Settings(maxEntries, relogEvery), new Stopwatch(() => ticks.get()))
    def advance(by: Duration): Unit = { ticks.addAndGet(by.toNanos); () }
    def lines(body: => Unit): List[(String, String)] = ClassLog.named(name).addedBy("")(body)
  }

  "a failure" should "warn in full the first time and count its identical repeats without warning" in {
    val rig = new Timed
    rig.lines(rig.log.failed("k", "boom")) shouldBe List("warn" -> "boom")
    rig.lines(rig.log.failed("k", "boom")) shouldBe List("debug" -> "k — same failure as already logged; not repeating it at WARN")
  }

  it should "warn again once the relog window has passed, naming the repeats it held back" in {
    val rig = new Timed(relogEvery = Duration.ofMinutes(10))
    rig.log.failed("k", "boom")
    rig.log.failed("k", "boom")
    rig.log.failed("k", "boom")
    rig.advance(Duration.ofMinutes(10))
    rig.lines(rig.log.failed("k", "boom")) shouldBe List("warn" -> "boom\n  (still failing; 2 identical repeat(s) since last logged)")
  }

  it should "warn in full when its detail changed, naming the repeats of the previous one held back" in {
    val rig = new Timed
    rig.log.failed("k", "boom")
    rig.log.failed("k", "boom")
    rig.lines(rig.log.failed("k", "bang")) shouldBe List("warn" -> "bang\n  (changed after 1 unlogged repeat(s) of the previous failure)")
  }

  it should "warn plainly when its detail changed and nothing was held back" in {
    val rig = new Timed
    rig.log.failed("k", "boom")
    rig.lines(rig.log.failed("k", "bang")) shouldBe List("warn" -> "bang")
  }

  it should "count two details as one failure when their sameness is equal" in {
    val rig = new Timed
    rig.log.failed("k", "timeout after 3s", sameness = "timeout")
    rig.lines(rig.log.failed("k", "timeout after 4s", sameness = "timeout")).map(_._1) shouldBe List("debug")
  }

  "a recovery" should "say at INFO how many repeats it held back" in {
    val rig = new Timed
    rig.log.failed("k", "boom")
    rig.log.failed("k", "boom")
    rig.lines(rig.log.cleared("k", "answered")) shouldBe List("info" -> "k — answered after its logged failure (1 unlogged repeat(s))")
  }

  "an evicted key" should "say at INFO that its held-back repeats were not logged" in {
    val rig = new Timed(maxEntries = 1)
    rig.log.failed("a", "boom")
    rig.log.failed("a", "boom")
    rig.lines(rig.log.failed("b", "boom")) shouldBe List(
      "info" -> "a — 1 repeat(s) of its failure were not logged (no longer tracked)", "warn" -> "boom")
  }

  it should "be the least recently asked key, so a key asked again is kept and its idle neighbour goes quietly" in {
    val rig = new Timed(maxEntries = 2)
    rig.log.failed("a", "boom"); rig.log.failed("a", "boom")
    rig.log.failed("b", "boom")
    rig.log.failed("a", "boom")               // a was asked after b: b is the eldest now, and held nothing back
    thePoint {
      rig.lines(rig.log.failed("c", "boom")) shouldBe List("warn" -> "boom")
    }
  }

  "a key within the bound" should "never say it was evicted, whatever its held-back repeats" in {
    val rig = new Timed(maxEntries = 2)
    rig.log.failed("a", "boom"); rig.log.failed("a", "boom")
    thePoint {
      rig.lines(rig.log.failed("b", "boom")) shouldBe List("warn" -> "boom")
    }
  }
}
