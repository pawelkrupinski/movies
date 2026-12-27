package tools

import scala.util.control.NoStackTrace

/**
 * The host a failed request went to, carried BY ITS FAILURE: an `HttpTimeoutException`, a refused connection or another
 * `IOException` names no URL, and the identity questions' memory releases a failed ask by the host it failed against
 * (`HostRecovery`). The host breaker, in every fetch chain, marks each failure it sees with the host it was asked of
 * ([[mark]]), as a suppressed exception -- so the mark travels with the failure, whichever thread made the request, up
 * to the ask that reads it ([[of]]; `FailedAskHost.of`).
 */
final class RequestedHost private (val host: String)
    extends RuntimeException(s"requested host $host") with NoStackTrace

object RequestedHost {
  /** `failure`, a request to `host`'s: marked once, by the innermost breaker it passed. */
  def mark(failure: Throwable, host: String): Unit = if of(failure).isEmpty then failure.addSuppressed(new RequestedHost(host))

  /** The host `failure` was marked with, if a breaker saw it. */
  def of(failure: Throwable): Option[String] = failure.getSuppressed.collectFirst { case marked: RequestedHost => marked.host }
}
