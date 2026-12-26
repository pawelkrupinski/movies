package services.identitystaging

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class IdentityStagingPublisherOutcomeSpec extends AnyFlatSpec with Matchers {
  "The last publish before stopping" should "say why it ended badly: out of time, or failed" in {
    IdentityStagingPublisher.lastPublishOutcome(new java.util.concurrent.TimeoutException("slow")) shouldBe "did not finish within 1 minute"
    IdentityStagingPublisher.lastPublishOutcome(new IllegalStateException("store down")) shouldBe "failed"
  }

  it should "log the failure's own cause, or the wait's when it has none" in {
    val cause = new IllegalStateException("store down")
    IdentityStagingPublisher.causeOf(new java.util.concurrent.ExecutionException(cause)) shouldBe cause
    IdentityStagingPublisher.causeOf(cause) shouldBe cause
  }
}
