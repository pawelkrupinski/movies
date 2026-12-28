package tools

import scala.concurrent.duration.*

import play.api.Logging

/**
 * A PROACTIVE per-host request pacer: each paced host's requests are spaced `intervalFor(url)` apart by the slots
 * `pace` hands out ([[FleetHostPace]]), and a caller parks until its slot comes round. Hosts WITHOUT an interval pass
 * straight through — the common case pays nothing but a lookup miss.
 *
 * [[ThrottledHttpFetch]] is the reactive half of rate-limit handling: it waits only once a host has already answered
 * 429. That is the right behaviour for a host we normally stay well under (TMDB), but the wrong shape for one we
 * out-run structurally — there, every sweep discovers the limit by tripping it, the fleet stands down for the pause,
 * and the scrape budget upstream ([[services.cinemas.common.AdaptiveTimeoutScraper]]) cuts the venue before the retry
 * lands. Pacing is global per host, not per thread, so it holds however many worker threads or `ParallelDetailFetch`
 * slots fan out onto the same origin — the property the burst-y `maxConcurrent` caps alone cannot give.
 *
 * Two shapes, one class, told apart only by their `pace` and how a caller meets a slot (`hostWait`, [[HostWait]]):
 *  - one process ([[PacedHttpFetch.perProcess]]: an [[InMemoryFleetHostPace]]) — the `HostPolicies`
 *    `minRequestInterval`, each slot met as the chain's root chose: waited for however far off ([[HostWait.parked]]),
 *    or, past a horizon, turned back as below ([[HostWait.deferredPast]]). Wired INSIDE [[HostCircuitBreakerHttpFetch]], so a
 *    fast-failed call neither takes nor waits for a slot, and inside [[ThrottledHttpFetch]], so a 429 gate still
 *    overrides the steady-state pace.
 *  - the whole fleet (a [[MongoFleetHostPace]], [[PacedHttpFetch.FleetHorizon]]) — a host every country's worker shares
 *    from one egress, Wikidata ([[HostPolicies.fleetIntervalFor]]). A slot within `horizon` is waited for; one further
 *    off is not: the request fails fast as the host's breaker does, a [[CircuitOpenException]] naming when to come
 *    back, so a queue task gives its attempt back and waits until then (`HandlerOutcome.Deferred`) while every other
 *    task goes on — backpressure, never a pool thread parked behind a backlog. Wired outside the breaker and the 429
 *    gate: a call it turns back never reaches them.
 *
 * `paceName` is how the logs and a turned-back request name this pace.
 */
final class PacedHttpFetch(delegate: HttpFetch, pace: FleetHostPace, intervalFor: String => Option[FiniteDuration],
                           hostWait: HostWait, clock: java.time.Clock, paceName: String = "the pace")
    extends ForwardingHttpFetch with Logging {

  private def hostOf(url: String): Option[String] = UrlHost.of(url)

  /** Take this host's next slot and park until it comes round — or, past the horizon, turn the request back. */
  protected def next(url: String): HttpFetch = delegate
  protected def around[T](url: String)(call: HttpFetch => T): T = {
    for  interval <- intervalFor(url); host <- hostOf(url)  do {
      val at = clock.instant()
      pace.take(host, interval, hostWait.horizon, at) match {
        case Right(slot) => hostWait.await(host, java.time.Duration.between(at, slot).toMillis, s"$paceName for this host")
        case Left(next) =>
          throw new CircuitOpenException(host, java.time.Duration.between(at, next).toMillis.max(1L), Some(s"$paceName for this host"))
      }
    }
    call(delegate)
  }

  /** Delegated UNPACED, matching [[ThrottledHttpFetch]]'s treatment of the same method. Pacing here would mean blocking
   *  a pool thread on `sleep` before handing off, or degrading `RealHttpFetch`'s genuine async path into
   *  `supplyAsync(get)` on the common pool — the exact bounce HeliosClient was moved off getAsync to avoid. No
   *  production caller uses this today; the warning fires if one ever routes a PACED host through it, so the hole
   *  surfaces loudly instead of silently unpacing that host. */
  override def getAsync(url: String): java.util.concurrent.CompletableFuture[String] = {
    if intervalFor(url).isDefined then logger.warn(s"getAsync bypasses $paceName configured for $url — use get to stay paced.")
    delegate.getAsync(url)
  }
}

object PacedHttpFetch {

  /** How far off a fleet slot is still waited for: further, and the request comes back later instead of holding its thread. */
  val FleetHorizon: FiniteDuration = 2.seconds

  /** This process's own pace: its slots in memory, each met as `hostWait` says. */
  def perProcess(delegate: HttpFetch, intervalFor: String => Option[FiniteDuration], clock: java.time.Clock,
                 hostWait: HostWait): PacedHttpFetch =
    new PacedHttpFetch(delegate, new InMemoryFleetHostPace, intervalFor, hostWait, clock)

  /** The pacing interval for `url`'s host, read off the one per-host policy table
   *  ([[HostPolicies]]) so a paced host is a DATA row like any
   *  other host override — never an if-branch here. */
  def configuredInterval(hostPace: (PaceKnob, HostPace) => HostPace): String => Option[FiniteDuration] =
    url => HostPolicies.requestIntervalFor(url, hostPace).map(_.toMillis.millis)

  /** The fleet-wide pacing interval for `url`'s host ([[HostPolicies.fleetIntervalFor]]), its knob read live. */
  def configuredFleetInterval(hostPace: (PaceKnob, HostPace) => HostPace): String => Option[FiniteDuration] =
    url => HostPolicies.fleetIntervalFor(url, hostPace).map(_.toMillis.millis)
}
