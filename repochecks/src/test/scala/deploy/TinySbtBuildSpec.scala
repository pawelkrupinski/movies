package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** When [[TinySbtBuild]] gives up on a run: a spec's bound counts from the end of sbt's boot. */
class TinySbtBuildSpec extends AnyFlatSpec with Matchers {

  "a run whose boot took 273 s" should "have its whole bound from there, not what a longest boot left of it" in {
    // Order independence #163: killed 300 s in, 27 s after its boot, for a bound of 60 s
    TinySbtBuild.outOfTime(elapsed = 300, bootedAt = Some(273), seconds = 60) shouldBe false
    TinySbtBuild.outOfTime(elapsed = 332, bootedAt = Some(273), seconds = 60) shouldBe false
    TinySbtBuild.outOfTime(elapsed = 333, bootedAt = Some(273), seconds = 60) shouldBe true
  }

  "a run that booted fast" should "not be left the time a slow boot would have had" in {
    TinySbtBuild.outOfTime(elapsed = 80, bootedAt = Some(20), seconds = 60) shouldBe true
  }

  "a run that never boots" should "be given up on at the boot's own limit" in {
    TinySbtBuild.outOfTime(TinySbtBuild.BootSeconds - 1, bootedAt = None, seconds = 60) shouldBe false
    TinySbtBuild.outOfTime(TinySbtBuild.BootSeconds, bootedAt = None, seconds = 60) shouldBe true
  }
}
