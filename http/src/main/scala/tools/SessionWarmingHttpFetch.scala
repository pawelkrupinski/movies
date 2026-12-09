package tools

/**
 * Wraps a fetch so a failed GET first warms a session by hitting `warmUrl`, then
 * retries the original GET once. For Multikino through the residential proxy:
 * several locations' films API returns 401 on a cold call (with no WWW-Authenticate,
 * which a client carrying a proxy Authenticator used to throw as `IOException:
 * WWW-Authenticate header missing`; RealHttpFetch now sends the proxy's credentials
 * up front, so it is an `HttpStatusException` 401), but 200 once the homepage has set a session cookie on that egress IP — verified
 * 2026-06-16. Warming inside the proxy leg lets it serve via the proxy instead of
 * the surrounding FallbackHttpFetch rolling to direct.
 *
 * Two requirements on `delegate`, both met by a proxied [[RealHttpFetch]] pinned
 * to one IP: it keeps a cookie jar across calls (so the warm's cookie rides the
 * retry), and it uses a STICKY egress (Multikino's session cookie is IP-bound, so
 * a rotating proxy would warm on one IP and retry on another → still 401).
 */
class SessionWarmingHttpFetch(delegate: HttpFetch, warmUrl: String) extends ForwardingHttpFetch with GetOnlyHttpFetch with play.api.Logging {

  protected def next(url: String): HttpFetch = delegate
  protected def around[T](url: String)(call: HttpFetch => T): T = warmAndRetry(call(delegate))

  // Same reason as FallbackHttpFetch's override: the base default would drop the
  // caller's headers. Multikino (this wrapper's only production user) authenticates
  // with a cookie, so nothing depends on it today — but a delegating wrapper that
  // silently discards half its input is a trap for the next caller.
  override def get(url: String, headers: Map[String, String]): String =
    warmAndRetry(delegate.get(url, headers))

  override def getBytes(url: String): Array[Byte] = warmAndRetry(delegate.getBytes(url))

  private def warmAndRetry[T](attempt: => T): T =
    try attempt
    catch {
      case e: Exception =>
        logger.warn(s"a cold read failed (${e.getMessage}): warming the session at $warmUrl and reading once more")
        BestEffort(delegate.get(warmUrl))
        attempt
    }
}
