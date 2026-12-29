package tools

import scala.concurrent.duration.FiniteDuration

/** What one failed HTTP request was, named once. Every layer that reacts to a failure -- the on-the-spot retry
 *  ([[RetryingHttpFetch.recoverable]]), the 429 gate (`ThrottledHttpFetch`), the host breaker ([[HostFailure]]), the
 *  lookup fill's back-off (`LookupFillLiveFetch`), the uptime monitor (`UptimeSampling`) and the outcome counter
 *  ([[HttpOutcome.classify]]) -- asks [[HttpFailureKinds.of]] what it was, then says which kinds matter to it. The
 *  layers still differ (a 500 is retried but no overload, a 403 is a breaker failure but no retry), and each difference
 *  is now a kind named in that layer's match, not a status range drawn again. `status` is the HTTP status the failure
 *  carries, when it carries one (a paid egress provider's own, for [[ProviderRefused]]). */
enum HttpFailureKind(val status: Option[Int]) {
  /** Our own caller abandoned the call before the host answered ([[CallerCancelled]]). */
  case CallerCancelled extends HttpFailureKind(None)
  /** The host asking us to slow down: a 429, or a 503 that says when to come back (`Retry-After`). */
  case RateLimited(code: Int, retryAfter: Option[FiniteDuration]) extends HttpFailureKind(Some(code))
  /** A backend at or past capacity: a 502, a 504, or a 503 with no `Retry-After`. */
  case Overloaded(code: Int) extends HttpFailureKind(Some(code))
  /** Any other server error: a 500, a 501, a 505-599, or a status past 599. */
  case ServerError(code: Int) extends HttpFailureKind(Some(code))
  /** A 404: the host's answer about the URL. */
  case NotFound extends HttpFailureKind(Some(404))
  /** A 410: the listing withdrawn, the host's answer about the URL. */
  case Gone extends HttpFailureKind(Some(410))
  /** A 403: the host refusing us (a bot wall, a datacentre-IP ban). */
  case Blocked extends HttpFailureKind(Some(403))
  /** Any other status surfaced as a failure: another 4xx (400, 401, 405, ...), or a status below 400. */
  case ClientError(code: Int) extends HttpFailureKind(Some(code))
  /** A paid egress provider failing on its own account ([[EgressProviderException]]), with its own status; its
   *  message read as `HTTP nnn ...` when it reads so. */
  case ProviderRefused(code: Int, statusInMessage: Option[Int]) extends HttpFailureKind(Some(code))
  /** A host breaker turning the call back without sending it ([[CircuitOpenException]]). */
  case CircuitOpen extends HttpFailureKind(None)
  /** A replayed fixture's miss (`FileNotFoundException`): the network never throws it, and it is permanent. */
  case ReplayMiss extends HttpFailureKind(None)
  /** A connect or request timeout. */
  case TimedOut extends HttpFailureKind(None)
  /** Any other connection-layer failure: refused, unknown host, reset, TLS, a refused redirect. */
  case ConnectionFailed extends HttpFailureKind(None)
  /** A 2xx body that failed its content check ([[UnexpectedBodyException]]). */
  case UnexpectedContent extends HttpFailureKind(None)
  /** Anything else; a runtime failure whose message reads `HTTP nnn ...` (an untyped status) carries that status. */
  case Unclassified(statusInMessage: Option[Int]) extends HttpFailureKind(None)
}

object HttpFailureKinds {
  import HttpFailureKind.*

  private val UntypedStatus = "HTTP (\\d\\d\\d) .*".r

  /** The kind of `failure`. The exception types it reads are disjoint, so the order only matters within one type: a
   *  timeout is an `IOException`, read before the rest of the connection layer. A wrapper (a `CompletionException`)
   *  is not looked through: an async caller unwraps it first. */
  def of(failure: Throwable): HttpFailureKind = failure match {
    case status: HttpStatusException             => ofStatus(status.code, status.retryAfter)
    case provider: EgressProviderException       => ProviderRefused(provider.providerStatus, statusInMessage(provider))
    case io: java.io.IOException                 => ofConnection(io)
    case _: UnexpectedBodyException              => UnexpectedContent
    case _ if tools.CallerCancelled(failure)    => CallerCancelled
    case other                                   => Unclassified(statusInMessage(other))
  }

  private def ofConnection(failure: java.io.IOException): HttpFailureKind = failure match {
    case _: CircuitOpenException                 => CircuitOpen
    case _: java.io.FileNotFoundException        => ReplayMiss
    case _: java.net.http.HttpTimeoutException   => TimedOut
    case _                                       => ConnectionFailed
  }

  private def ofStatus(code: Int, retryAfter: Option[FiniteDuration]): HttpFailureKind = code match {
    case 429                                => RateLimited(code, retryAfter)
    case 503 if retryAfter.isDefined        => RateLimited(code, retryAfter)
    case 502 | 503 | 504                    => Overloaded(code)
    case 404                                => NotFound
    case 410                                => Gone
    case 403                                => Blocked
    case _ if code >= 500                   => ServerError(code)
    case _                                  => ClientError(code)
  }

  /** The status an untyped runtime failure's message names (`HTTP 503 for GET ...`), the shape thrown before
   *  [[HttpStatusException]] carried it typed. */
  private def statusInMessage(failure: Throwable): Option[Int] = failure match {
    case runtime: RuntimeException => Option(runtime.getMessage).collect { case UntypedStatus(code) => code.nn.toInt } // `.nn`: the pattern's one group always matched
    case _                         => None
  }
}
