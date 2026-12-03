package services.closure

import models.KinoEtiuda
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ClosureRetirementPlanSpec extends AnyFlatSpec with Matchers {

  "ClosureRetirement.planOf" should "send a venue no request could be made for to be retired by hand" in {
    val candidate = ClosureCandidate(KinoEtiuda, hasFallback = false)
    ClosureRetirement.planOf(Seq((candidate, "evidence", None))) shouldBe ClosureRetirement.Plan(Seq((candidate, "evidence")), Map.empty)
  }

  it should "plan nothing for no closed venue" in {
    ClosureRetirement.planOf(Nil) shouldBe ClosureRetirement.Plan(Nil, Map.empty)
  }
}
