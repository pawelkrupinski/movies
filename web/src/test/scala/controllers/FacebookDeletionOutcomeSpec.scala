package controllers

import models.UserId

import services.auth.FacebookUserId

import controllers.FacebookDataDeletionController.Outcome
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FacebookDeletionOutcomeSpec extends AnyFlatSpec with Matchers {
  "the data-deletion outcome" should "answer an error only for a failed attempt" in {
    FacebookDataDeletionController.outcomeOf(FacebookUserId("fb1"), Left("boom")) shouldBe Outcome.Failed(FacebookUserId("fb1"), "boom")
    FacebookDataDeletionController.outcomeOf(FacebookUserId("fb1"), Right(Some(UserId("u1")))) shouldBe Outcome.Removed(FacebookUserId("fb1"), UserId("u1"))
    FacebookDataDeletionController.outcomeOf(FacebookUserId("fb1"), Right(None)) shouldBe Outcome.NoAccount(FacebookUserId("fb1"))
    Outcome.Failed(FacebookUserId("fb1"), "boom").answer.isLeft shouldBe true
    Outcome.Removed(FacebookUserId("fb1"), UserId("u1")).answer shouldBe Right(())
    Outcome.NoAccount(FacebookUserId("fb1")).answer shouldBe Right(())
  }
}
