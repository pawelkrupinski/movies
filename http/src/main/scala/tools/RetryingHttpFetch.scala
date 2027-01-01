package tools

import scala.concurrent.duration.*

/**
 * A recoverable failure asked again on the spot: a request that timed out, lost its connection or met a server error is
 * tried up to [[RetryingHttpFetch.Attempts]] times, a short backoff between ([[RetryWithBackoff]]), before it fails to
 * its caller — who remembers it and asks again later, on a backoff of its own (the identity questions' memory). What a
 * retry cannot change fails at once: a 404/410 (the source's answer), another 4xx, a body the parser refused.
 *
 * Between the 429 gate and the host breaker ([[modules.wiring.HttpWiring.pacedWire]]): a rate limit is the gate's (it
 * waits the host's `Retry-After` for every caller), and each attempt goes through the breaker, so a host down for good
 * trips it and is asked no more — its [[CircuitOpenException]] is never retried. GETs only: a POST may not be safe to
 * send twice.
 *
 * Logs the call's failure once, at WARN ([[RetryWithBackoff.GivenUp.Attempt]]): the call is one attempt of its caller's,
 * whose own give-up is the ERROR (a scrape's `RetryingCinemaScraper`, a task's `TaskSettlement`). At ERROR here, one venue
 * answering 520 wrote 9 of these beside its scrape's 3 a round (Alert backtest #169). A call that recovered says nothing
 * above DEBUG; the wire below, built knowing it ([[GetFailures.WarnedByRetryAbove]]), keeps each attempt's own line at
 * DEBUG. The line names the URL masked ([[RedactedUrl]]): a URL may carry a key.
 */
final class RetryingHttpFetch(underlying: HttpFetch, sleep: Long => Unit, attempts: Int = RetryingHttpFetch.Attempts,
                              initialBackoff: FiniteDuration = RetryingHttpFetch.InitialBackoff)
    extends ForwardingHttpFetch {
  protected def next(url: String): HttpFetch = underlying
  protected def around[T](url: String)(call: HttpFetch => T): T = {
    val shown = RedactedUrl(url)
    def describe(failure: Throwable): String =
      s"${failure.getClass.getSimpleName}: ${Option(failure.getMessage).fold("null")(_.replace(url, shown))}"
    RetryWithBackoff(s"GET $shown", attempts, initialBackoff, sleep, retryOn = RetryingHttpFetch.recoverable,
      givenUp = RetryWithBackoff.GivenUp.Attempt(describe))(call(underlying))
  }

  override def post(url: String, body: String, contentType: String): String = underlying.post(url, body, contentType)

  // HttpRead's POSTed JSON reads send through this one: a POST, sent once like the others.
  override def postReply(url: String, body: String, contentType: String): HttpReply = underlying.postReply(url, body, contentType)

  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String =
    underlying.post(url, body, contentType, headers)
}

object RetryingHttpFetch {
  /** Every try of one request, the first included. */
  val Attempts: Int = 3
  /** The first wait between tries, doubling, with full jitter. */
  val InitialBackoff: FiniteDuration = 500.millis

  /** A failure another try may not repeat: a timeout, a lost or refused connection, a server error that is no rate
   *  limit ([[HttpFailureKinds]]). An open breaker is the host down, asked again once it is not; a replayed fixture's
   *  miss is permanent; a rate limit is the 429 gate's, a 4xx and a refused body the source's answer. */
  def recoverable(e: Throwable): Boolean = HttpFailureKinds.of(e) match {
    case HttpFailureKind.Overloaded(_) | HttpFailureKind.ServerError(_) | HttpFailureKind.TimedOut |
         HttpFailureKind.ConnectionFailed => true
    case _                                => false
  }
}
