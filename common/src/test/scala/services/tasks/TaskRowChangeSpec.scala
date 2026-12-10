package services.tasks

import java.time.Instant

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TaskRowChangeSpec extends AnyFlatSpec with Matchers {
  private val retryAt = Some(Instant.parse("2026-12-03T10:00:00Z"))

  "TaskRowChange.released" should "send a held task back to waiting, eligible at the backoff, refunding the attempt when asked" in {
    TaskRowChange.released(Some("boom"), retryAt, refundAttempt = AttemptRefund.Refund) shouldBe
      TaskRowChange(TaskState.Waiting, lease = None, nextEligibleAt = Some(retryAt), attemptsBy = -1, lastError = Some("boom"))
  }

  it should "refund nothing otherwise" in {
    TaskRowChange.released(None, None, refundAttempt = AttemptRefund.Keep).attemptsBy shouldBe 0
  }
}
