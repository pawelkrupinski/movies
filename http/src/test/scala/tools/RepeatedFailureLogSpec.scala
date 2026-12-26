package tools

import java.time.Duration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

class RepeatedFailureLogSpec extends AnyFlatSpec with Matchers {

  private val Hour = Duration.ofHours(1).toNanos

  /** A log over a stopwatch the spec moves by hand, on a logger of its own. */
  private final class Rig(settings: RepeatedFailureLog.Settings = RepeatedFailureLog.Settings(relogEvery = Duration.ofHours(1))) {
    val logged = new LoggedLines
    var nanos  = 0L
    val log    = new RepeatedFailureLog(logged.logger, settings, new Stopwatch(() => nanos))
  }

  "a failure" should "be warned in full the first time and held back at DEBUG while it repeats" in {
    val rig = new Rig
    rig.log.failed("k", "boom")
    rig.log.failed("k", "boom")
    rig.log.failed("k", "boom")
    thePoint {
      rig.logged.lines shouldBe List("warn" -> "boom",
        "debug" -> "k — same failure as already logged; not repeating it at WARN",
        "debug" -> "k — same failure as already logged; not repeating it at WARN")
    }
  }

  it should "be warned again, with its count, once the relog window has run out, and not a nanosecond before" in {
    val rig = new Rig
    rig.log.failed("k", "boom")
    rig.nanos = Hour - 1
    rig.log.failed("k", "boom")
    rig.logged.lines.map(_._1) shouldBe List("warn", "debug")
    rig.nanos = Hour
    rig.log.failed("k", "boom")
    rig.logged.lines.last shouldBe ("warn" -> "boom\n  (still failing; 1 identical repeat(s) since last logged)")
    rig.log.failed("k", "boom")
    rig.logged.lines.last._1 shouldBe "debug"
  }

  it should "be warned afresh when its detail changes, naming the repeats held back, if any" in {
    val rig = new Rig
    rig.log.failed("k", "403")
    rig.log.failed("k", "503")
    rig.logged.lines.last shouldBe ("warn" -> "503")
    rig.log.failed("k", "503")
    rig.log.failed("k", "503")
    rig.log.failed("k", "500")
    rig.logged.lines.last shouldBe ("warn" -> "500\n  (changed after 2 unlogged repeat(s) of the previous failure)")
  }

  it should "count as the same when its `sameness` is, however its detail varies, and differ when only the detail does" in {
    val rig = new Rig
    rig.log.failed("k", "A at url-1", "A")
    rig.log.failed("k", "A at url-2", "A")
    rig.logged.lines.map(_._1) shouldBe List("warn", "debug")
    rig.log.failed("k", "A at url-3", "B")
    rig.logged.lines.last._1 shouldBe "warn"
    rig.log.failed("other", "same", "")
    rig.log.failed("other", "different")
    rig.logged.lines.last._1 shouldBe "warn"
  }

  "a recovery" should "be logged with the repeats it held back, once, and a key that never failed says nothing" in {
    val rig = new Rig
    rig.log.cleared("never", "answered")
    rig.log.failed("k", "boom")
    rig.log.failed("k", "boom")
    rig.log.cleared("k", "answered")
    rig.log.cleared("k", "answered")
    rig.logged.lines.drop(2) shouldBe List("info" -> "k — answered after its logged failure (1 unlogged repeat(s))")
    rig.log.tracked shouldBe 0
  }

  "the tracked keys" should "be bounded, the least recently asked evicted first, saying what an eviction held back" in {
    val rig = new Rig(RepeatedFailureLog.Settings(maxEntries = 2))
    rig.log.failed("a", "boom"); rig.log.failed("a", "boom")
    rig.log.failed("b", "boom")
    rig.log.failed("a", "boom")               // a was asked after b: b is the eldest now
    rig.log.tracked shouldBe 2
    rig.log.failed("c", "boom")               // evicts b, which held back nothing
    rig.log.tracked shouldBe 2
    rig.logged.lines.exists(_._1 == "info") shouldBe false
    rig.log.failed("d", "boom")               // evicts a, which held back two repeats
    rig.log.tracked shouldBe 2
    thePoint {
      rig.logged.at("info") shouldBe List("a — 2 repeat(s) of its failure were not logged (no longer tracked)")
    }
  }

  it should "hold exactly maxEntries keys without evicting any" in {
    val rig = new Rig(RepeatedFailureLog.Settings(maxEntries = 2))
    rig.log.failed("a", "boom"); rig.log.failed("a", "boom")
    rig.log.failed("b", "boom")
    rig.log.tracked shouldBe 2
    rig.logged.at("info") shouldBe empty
    rig.log.failed("a", "boom")
    rig.logged.lines.last._1 shouldBe "debug"
  }

  "the settings" should "refuse no room for a key and accept one" in {
    the[IllegalArgumentException] thrownBy RepeatedFailureLog.Settings(maxEntries = 0) should have message
      "requirement failed: maxEntries must be positive"
    RepeatedFailureLog.Settings(maxEntries = 1).maxEntries shouldBe 1
  }
}
