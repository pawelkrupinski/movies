package services.tasks

import java.time.{Clock, Instant}
import java.util.concurrent.ConcurrentHashMap

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import play.api.Logging
import tools.ProxyProbe

/**
 * The cinemas parked because the residential proxy is down — parked on that CAUSE, not on their own failure count —
 * and the one probe that decides both ends of it: a venue is parked here only when its scrape failed on the proxy leg
 * AND the probe says the proxy is down, and every venue parked here is released the moment the same probe passes
 * again. The check that parked it is the check that un-parks it.
 *
 * WHY (2026-10-27): Decodo answered every CONNECT with 503 from 17:00Z. Each proxied venue spent its retry budget and
 * was parked on its normal freshness window by [[ScrapeFreshnessPolicy]] — 637 in PL, 189 in the UK — so the proxy
 * coming back would have been noticed one venue at a time, up to a whole window later (UK/ES 7h, DE 10h, US 14h).
 * Parked here, they are all due again within one [[ProxyParking.ProbeInterval]] of the proxy answering.
 *
 * In memory, like the failure streak beside it: a restart forgets who is parked here, and those venues fall back on
 * the normal window they were stamped onto when parked — never worse than before this existed.
 */
final class ProxyParking(probe: ProxyProbe, clock: Clock, interval: FiniteDuration = ProxyParking.ProbeInterval)
    extends Logging {

  private val parked = ConcurrentHashMap.newKeySet[String]()

  // The last verdict and when it was taken: a park asks the probe at most once per `interval`, however many venues
  // fail inside it -- ONE caller probes (no lock held across the probe's IO), the rest are answered from the last verdict.
  private val verdict = new tools.concurrent.ExpiringSnapshot[(Boolean, Instant)]

  /** Park `key` on the proxy being down — if the probe says it is. False (and nothing parked) when it passes: the
   *  venue's failure is then its own. `now` is the failing task's one clock read, which the verdict's age is judged at. */
  def parkIfProxyDown(key: String, now: Instant): Boolean = {
    val down = !probeAtMost(interval, now)
    if down then { parked.add(key); () }
    down
  }

  /** `key` scraped fine: whatever parked it is over. */
  def released(key: String): Unit = { parked.remove(key); () }

  /** How many venues are parked on the proxy right now. */
  def size: Int = parked.size

  def isParked(key: String): Boolean = parked.contains(key)

  /** The recovery check: with anything parked, ask the probe afresh; when it passes, hand back every parked venue
   *  (and forget them). Nothing parked → no probe at all. */
  def releaseIfRecovered(): Seq[String] =
    if parked.isEmpty then Nil
    else if !probeAtMost(Duration.Zero, clock.instant()) then Nil
    else {
      val released = parked.asScala.toSeq.sorted
      released.foreach(parked.remove)
      released
    }

  private def probeAtMost(maxAge: FiniteDuration, now: Instant): Boolean = {
    verdict.get(held => !ProxyParking.fresh(held, maxAge, now)) {
      val passes = probe.passes()
      ProxyParking.changed(verdict.peek, passes).foreach(logger.warn(_))
      Some(passes -> now)
    }.exists(_._1)
  }

}

object ProxyParking {
  /** Whether the last `verdict` (passes, probed at) is younger than `maxAge` at `now`: not when there is none, or `maxAge`
   *  asks for a fresh probe. */
  private[tasks] def fresh(verdict: Option[(Boolean, Instant)], maxAge: FiniteDuration, now: Instant): Boolean =
    verdict.exists { case (_, at) => maxAge > Duration.Zero && at.plusMillis(maxAge.toMillis).isAfter(now) }

  /** The warning a probe that `passes` owes when it turns the last `verdict`: none while it holds. */
  private[tasks] def changed(verdict: Option[(Boolean, Instant)], passes: Boolean): Option[String] =
    Option.when(verdict.forall(_._1 != passes)) {
      val was = verdict.fold("unknown")(v => if v._1 then "passing" else "failing")
      s"residential proxy probe: ${if passes then "PASSES" else "FAILS"} (was $was)"
    }


  /** How often the recovery check probes while anything is parked — the most a recovered proxy waits to be noticed. */
  val ProbeInterval: FiniteDuration = 30.seconds

  /** The causes a venue is parked on, as the `kinowo_worker_scrapes_parked` gauge labels them. */
  object Cause {
    val ResidentialProxyDown = "residential_proxy_down"
    val OwnFailures          = "own_failures"
    val all: Seq[String]     = Seq(ResidentialProxyDown, OwnFailures)
  }
}
