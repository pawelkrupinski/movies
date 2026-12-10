package services.sharecards

import java.time.Instant

import play.api.Logging
import services.facebook.{AppUsage, FacebookReply, FacebookScrape, FacebookUsageBrake}

/** What Facebook's answer to a re-scrape does. Sent: the page is gone from the queue, and when Facebook says the app's
 *  hourly allowance is nearly spent the fleet waits ([[FacebookUsageBrake]]) before the next. Rate-limited: the whole
 *  fleet's quota waits [[RescrapePacing.RateLimitHold]] and the page goes back without spending an attempt.
 *  Unavailable (unreachable, a 5xx): the same for [[RescrapePacing.UnavailableHold]]. Refused: that page alone retries,
 *  backing off, and is dropped after [[RescrapePacing.MaxAttempts]]. */
final class RescrapeReplies(store: FacebookRescrapeStore, brake: FacebookUsageBrake, metrics: ShareCardMetrics)
  extends Logging {

  /** Act at `now` on `reply`, Facebook's answer to the re-scrape of the claimed `page`. */
  def answered(page: RescrapeEntry, reply: FacebookReply, now: Instant): Unit = {
    val handling = RescrapeReplies.handling(page, reply.outcome, now)
    metrics.rescrape(handling.outcome)
    handling.warning.foreach(logger.warn(_))
    handling.note.foreach(logger.info(_))
    handling.holdUntil.foreach(store.holdSlots)
    handling.retryAt.fold(store.complete(page))((at, refund) => store.retry(page, at, refund))
    // After the page's own outcome is stored: a hold the fleet database refuses fails the tick,
    // and must not leave a page Facebook accepted claimed, to be sent again.
    reply.usage.foreach(paceOn)
  }

  /** Facebook's word on how much of the app's hourly allowance is spent, acted on by the fleet's
   *  [[FacebookUsageBrake]] — the same one the web's Facebook sign-ins report to. */
  private def paceOn(usage: AppUsage): Unit = {
    metrics.appUsage(usage.percent)
    brake.observe(usage).foreach(until =>
      logger.info(s"share card: Facebook says ${usage.percent}% of the app's hourly allowance is spent — every country waits until $until"))
  }
}

object RescrapeReplies {
  import RescrapePacing.*

  /** What one reply does: its `outcome` metered, the whole fleet's quota held until `holdUntil`, and the page completed
   *  -- or, with `retryAt`, put back due then (spending an attempt or not); `warning` / `note` are its log lines. */
  final case class Handling(outcome: String, holdUntil: Option[Instant] = None,
                            retryAt: Option[(Instant, services.tasks.AttemptRefund)] = None, warning: Option[String] = None, note: Option[String] = None)

  /** What Facebook's `outcome` for the claimed `page` does, at `now`. */
  def handling(page: RescrapeEntry, outcome: FacebookScrape, now: Instant): Handling = {
    val url = page.url
    outcome match {
      case FacebookScrape.Accepted => Handling(ShareCardMetrics.RescrapeOutcome.Sent)
      case FacebookScrape.RateLimited(why) =>
        val until = now.plusMillis(RateLimitHold.toMillis)
        Handling(ShareCardMetrics.RescrapeOutcome.RateLimited, Some(until), Some(until -> services.tasks.AttemptRefund.Refund),
          warning = Some(s"share card: Facebook rate-limited the re-scrape of $url ($why) — every country waits until $until"))
      case FacebookScrape.Unavailable(why) =>
        val until = now.plusMillis(UnavailableHold.toMillis)
        Handling(ShareCardMetrics.RescrapeOutcome.Failed, Some(until), Some(until -> services.tasks.AttemptRefund.Refund),
          note = Some(s"share card: Facebook unavailable for the re-scrape of $url ($why) — every country waits until $until"))
      case FacebookScrape.Refused(why) if page.attempts >= MaxAttempts =>
        Handling(ShareCardMetrics.RescrapeOutcome.Failed,
          warning = Some(s"share card: Facebook re-scrape of $url dropped after ${page.attempts} attempts: $why"))
      case FacebookScrape.Refused(why) =>
        Handling(ShareCardMetrics.RescrapeOutcome.Failed, retryAt = Some(now.plusMillis(backoff(page.attempts).toMillis) -> services.tasks.AttemptRefund.Keep),
          note = Some(s"share card: Facebook re-scrape of $url failed: $why"))
    }
  }
}
