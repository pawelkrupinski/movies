package controllers

import controllers.FacebookDataDeletionController.Outcome
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FacebookDeletionOutcomeSpec extends AnyFlatSpec with Matchers {
  "the data-deletion outcome" should "answer an error only for a failed attempt" in {
    FacebookDataDeletionController.outcomeOf("fb1", Left("boom")) shouldBe Outcome.Failed("fb1", "boom")
    FacebookDataDeletionController.outcomeOf("fb1", Right(Some("u1"))) shouldBe Outcome.Removed("fb1", "u1")
    FacebookDataDeletionController.outcomeOf("fb1", Right(None)) shouldBe Outcome.NoAccount("fb1")
    Outcome.Failed("fb1", "boom").answer.isLeft shouldBe true
    Outcome.Removed("fb1", "u1").answer shouldBe Right(())
    Outcome.NoAccount("fb1").answer shouldBe Right(())
  }
}
