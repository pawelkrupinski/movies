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
    rig.log.cleared("never")
    rig.log.tracked shouldBe 0
    rig.log.failed("k", "boom")
    rig.log.failed("k", "boom")
    rig.log.tracked shouldBe 1
    rig.log.cleared("k")
    rig.log.cleared("k")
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

  /** A log on a clock the spec moves, on a logger of its own, and what it warned about one key. */
  private final class Timed(relogEvery: Duration, maxEntries: Int = 16384) {
    private val name = s"RepeatedFailureLogSpec.${java.util.UUID.randomUUID()}"
    private val now  = new java.util.concurrent.atomic.AtomicLong(0L)
    private val log  = new RepeatedFailureLog(play.api.Logger(name), RepeatedFailureLog.Settings(maxEntries, relogEvery), new Stopwatch(() => now.get))
    def pass(elapsed: Duration): Unit = { now.addAndGet(elapsed.toNanos); () }
    /** The level and text of every line `failed(key, detail, sameness)` logs. */
    def failed(detail: String, key: String = "k", sameness: String = ""): List[(String, String)] =
      ClassLog.named(name).addedBy("")(log.failed(key, detail, sameness))
  }

  "a failure that keeps failing" should "be warned again, with its held-back count, once the relog window has passed" in {
    val timed = new Timed(Duration.ofMinutes(10))
    timed.failed("boom-relog") shouldBe List("warn" -> "boom-relog")
    timed.failed("boom-relog").map(_._1) shouldBe List("debug")
    timed.failed("boom-relog").map(_._1) shouldBe List("debug")
    timed.pass(Duration.ofMinutes(11))
    thePoint {
      timed.failed("boom-relog") shouldBe List("warn" -> "boom-relog\n  (still failing; 2 identical repeat(s) since last logged)")
    }
  }

  "a failure whose detail changes" should "be warned in full, naming the repeats of the previous one it held back" in {
    val timed = new Timed(Duration.ofHours(1))
    timed.failed("boom-first") shouldBe List("warn" -> "boom-first")
    timed.failed("boom-first").map(_._1) shouldBe List("debug")
    thePoint {
      timed.failed("boom-second") shouldBe List("warn" -> "boom-second\n  (changed after 1 unlogged repeat(s) of the previous failure)")
    }
  }

  "the settings" should "refuse no room for a key and accept one" in {
    the[IllegalArgumentException] thrownBy RepeatedFailureLog.Settings(maxEntries = 0) should have message
      "requirement failed: maxEntries must be positive"
    RepeatedFailureLog.Settings(maxEntries = 1).maxEntries shouldBe 1
  }

  "a failure that fails again" should "relog exactly when the window has fully passed, not a nanosecond before" in {
    val timed = new Timed(Duration.ofMinutes(10))
    timed.failed("boom") shouldBe List("warn" -> "boom")
    timed.pass(Duration.ofMinutes(10).minusNanos(1))
    timed.failed("boom").map(_._1) shouldBe List("debug")
    timed.pass(Duration.ofNanos(1))      // loggedAt stays the first warning's: the window is now exactly over
    thePoint {
      timed.failed("boom") shouldBe List("warn" -> "boom\n  (still failing; 1 identical repeat(s) since last logged)")
    }
  }

  "a failure whose detail changes with nothing held back" should "be warned as itself, with no count" in {
    val timed = new Timed(Duration.ofHours(1))
    timed.failed("first") shouldBe List("warn" -> "first")
    timed.failed("second") shouldBe List("warn" -> "second")
  }

  "two failures' sameness" should "decide whether they are one failure, the detail only when none is given" in {
    val timed = new Timed(Duration.ofHours(1))
    timed.failed("retry in 5s", sameness = "blocked") shouldBe List("warn" -> "retry in 5s")
    timed.failed("retry in 4s", sameness = "blocked").map(_._1) shouldBe List("debug")
    timed.failed("retry in 4s", sameness = "other") shouldBe List("warn" -> "retry in 4s\n  (changed after 1 unlogged repeat(s) of the previous failure)")
    timed.failed("plain one", key = "p") shouldBe List("warn" -> "plain one")
    timed.failed("plain two", key = "p") shouldBe List("warn" -> "plain two")
  }

  "an evicted key" should "warn afresh when it fails again, the eldest by ask order going first" in {
    val timed = new Timed(Duration.ofHours(1), maxEntries = 2)
    timed.failed("boom", key = "a")
    timed.failed("boom", key = "a").map(_._1) shouldBe List("debug")
    timed.failed("boom", key = "b")
    timed.failed("boom", key = "a").map(_._1) shouldBe List("debug")      // a asked after b: b is the eldest now
    timed.failed("boom", key = "c")                                        // evicts b
    thePoint {
      timed.failed("boom", key = "b") shouldBe List("warn" -> "boom")     // b was forgotten; this evicts a
    }
  }
}
