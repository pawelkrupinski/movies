package services.identityprojection

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import IdentityProjection.{Mode, Trigger}

/** What a projection's log lines and take changes name as having set it off. */
class ProjectionTriggersSpec extends AnyFlatSpec with Matchers {

  private def afterDeploy(): ProjectionTriggers = {
    val triggers = new ProjectionTriggers
    triggers.next(Mode.Changed) shouldBe "deploy"
    triggers
  }

  "next" should "name the process's first projection a deploy, whatever asked for it" in {
    val triggers = new ProjectionTriggers
    triggers.asked(Trigger.Scrape)
    triggers.next(Mode.Changed) shouldBe "deploy"
  }

  it should "name a periodic projection periodic, even when something asked" in {
    val triggers = afterDeploy()
    triggers.asked(Trigger.Answer)
    triggers.next(Mode.Periodic) shouldBe "periodic"
  }

  it should "name what asked, several joined by + in name order, and forget them once named" in {
    val triggers = afterDeploy()
    triggers.asked(Trigger.Scrape)
    triggers.asked(Trigger.FilmChange)
    triggers.asked(Trigger.Answer)
    triggers.asked(Trigger.Scrape)
    triggers.next(Mode.Changed) shouldBe "answer+film-change+scrape"
    triggers.next(Mode.Changed) shouldBe "retry"
  }
}
