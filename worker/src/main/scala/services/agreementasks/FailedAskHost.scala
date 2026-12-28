package services.agreementasks

import tools.{CircuitOpenException, HttpStatusException, UnexpectedBodyException}

/** The host a failed ask's request went to: what the agreement's asks ([[AgreementAsker]]), the lookup fill's ledger and
 *  its live reads remember a failure against, so a host's recovery ([[HostRecovery]]) releases every question it held. */
object FailedAskHost {
  /** The host `failure`'s request went to: the one its failure names (a status, a breaker that is open, a body that
   *  could not be read, the host breaker's mark on a timeout or a refused connection, [[tools.RequestedHost]]; through any
   *  wrapping), else `requested` (the host the asker itself knows it requested). Lower-cased, as the host breakers name
   *  it ([[HostRecovery]] releases a host's failures by that name). */
  def of(failure: Throwable, requested: Option[String] = None): Option[String] = {
    def urlHost(url: String) = tools.UrlHost.of(url)
    def named(e: Throwable, depth: Int): Option[String] = e match {
      case status: HttpStatusException   => urlHost(status.url)
      case open: CircuitOpenException    => Some(open.host)
      case body: UnexpectedBodyException => urlHost(body.url)
      case other                         =>
        tools.RequestedHost.of(other).orElse(if depth < 4 then Option(other.getCause).flatMap(named(_, depth + 1)) else None)
    }
    Option(failure).flatMap(named(_, 0)).orElse(requested).map(_.toLowerCase(java.util.Locale.ROOT))
  }
}
