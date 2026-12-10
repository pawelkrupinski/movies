package services.sharecards

import java.time.Instant

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.facebook.FacebookScrape

/** What Facebook's answer to a re-scrape does, decided over the answer and the claimed page alone. */
class RescrapeRepliesSpec extends AnyFlatSpec with Matchers {

  private val now = Instant.parse("2026-11-30T12:00:00Z")
  private def page(attempts: Int) = RescrapeEntry("pl", RescrapeTarget.Page("https://kinowo.example/f/1", false), now, attempts)

  "An accepted re-scrape" should "complete the page, holding nothing" in {
    RescrapeReplies.handling(page(1), FacebookScrape.Accepted, now) shouldBe RescrapeReplies.Handling(ShareCardMetrics.RescrapeOutcome.Sent)
  }

  "A rate limit or an outage" should "hold the fleet's quota and put the page back without spending an attempt" in {
    val limited = RescrapeReplies.handling(page(1), FacebookScrape.RateLimited("#4"), now)
    limited.holdUntil shouldBe Some(now.plusMillis(RescrapePacing.RateLimitHold.toMillis))
    limited.retryAt shouldBe limited.holdUntil.map(_ -> services.tasks.AttemptRefund.Refund)
    limited.outcome shouldBe ShareCardMetrics.RescrapeOutcome.RateLimited
    val down = RescrapeReplies.handling(page(1), FacebookScrape.Unavailable("503"), now)
    down.holdUntil shouldBe Some(now.plusMillis(RescrapePacing.UnavailableHold.toMillis))
    down.retryAt shouldBe down.holdUntil.map(_ -> services.tasks.AttemptRefund.Refund)
  }

  "A refusal" should "retry that page alone on its backoff, and drop it past its attempts" in {
    RescrapeReplies.handling(page(2), FacebookScrape.Refused("bad url"), now).retryAt shouldBe
      Some(now.plusMillis(RescrapePacing.backoff(2).toMillis) -> services.tasks.AttemptRefund.Keep)
    val dropped = RescrapeReplies.handling(page(RescrapePacing.MaxAttempts), FacebookScrape.Refused("bad url"), now)
    (dropped.retryAt, dropped.holdUntil) shouldBe (None, None)
    dropped.warning.exists(_.contains("dropped")) shouldBe true
  }
}
