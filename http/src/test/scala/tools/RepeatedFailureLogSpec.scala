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
}
