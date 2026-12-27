package tools

/** What a failed request says about its HOST, as [[HostCircuitBreakerHttpFetch]] reads it: whether it counts toward
 *  opening the host's breaker, whether it says nothing at all, which page it is about, and how it reads in one line. */
object HostFailure {

  /** Trip-worthy = the host is failing to serve us: a timeout (request OR connect —
   *  HttpConnectTimeoutException is a subtype), a 5xx, a 429, or a lower-level IO
   *  error (connection refused/reset).
   *
   *  429 and 403 are the 4xx that count. Every other 4xx is the host ANSWERING (404 is
   *  a real "not found" for the MC/RT slug probes) — but a 429 is it declining to,
   *  and `failureThreshold` CONSECUTIVE ones (any success resets the count) mean it
   *  is refusing us outright rather than shaping a burst. Without this the breaker
   *  could not open on the case that most needs it: Filmstarts 429'd every request
   *  for hours on 2026-07-18 while the worker kept firing ~14k of them an hour,
   *  since ThrottledHttpFetch's gate only paces retries and never gives up.
   *  A 403 on page after page is the same refusal by a bot wall: Flicks answered every page 403 from 2026-12-02
   *  ~15:25Z, direct and through the residential proxy, while the UK worker sent it ~1,600 requests an hour. One
   *  forbidden page is the host answering about that page, so a 403 counts once per page (`failingPage`). */
  def isTripWorthy(e: Throwable): Boolean = HttpFailureKinds.of(e) match {
    case HttpFailureKind.RateLimited(_, _) | HttpFailureKind.Overloaded(_) | HttpFailureKind.ServerError(_) |
         HttpFailureKind.Blocked                                                        => true
    // the whole connection layer, an open breaker and a replayed fixture's miss among it
    case HttpFailureKind.TimedOut | HttpFailureKind.ConnectionFailed | HttpFailureKind.CircuitOpen |
         HttpFailureKind.ReplayMiss                                                     => true
    case _                                                                              => false
  }

  /** A call that ended before the host could answer -- never sent ([[NeverSent]]), turned back by a pacer or gate
   *  wired inside the breaker ([[CircuitOpenException]]: our own wait, not the host's) or abandoned by its caller
   *  ([[CallerCancelled]]): neither a failure nor the host answering, so the breaker records nothing. An interrupted
   *  half-open probe used to count as an answer and close the breaker on a host that had said nothing. */
  def saysNothing(e: Throwable): Boolean = e match {
    case _: NeverSent | _: CircuitOpenException => true
    case other                                  => CallerCancelled(other)
  }

  /** The page a failure is about, when it is about one: a server error or a 403 is the host answering for that URL,
   *  so it counts once per page. Any other trip-worthy failure (a timeout, a lost connection, a 429) is the host's,
   *  and counts every time. */
  def failingPage(url: String, cause: Throwable): Option[String] = HttpFailureKinds.of(cause) match {
    case HttpFailureKind.Overloaded(_) | HttpFailureKind.ServerError(_) | HttpFailureKind.Blocked => Some(url)
    // a 503 saying when to come back is a server error about the page too; a 429 is the host's
    case HttpFailureKind.RateLimited(code, _) if code >= 500                                    => Some(url)
    case _                                                                                       => None
  }

  /** The causing failure as one short line for the breaker to carry — type plus
   *  message, since `SSLHandshakeException` and `HttpTimeoutException` are already
   *  half the diagnosis. Bounded, because it rides in an exception message that
   *  uptime truncates. */
  def describe(cause: Throwable): String = {
    val message = Option(cause.getMessage).getOrElse("")
    val line    = if message.isEmpty then cause.getClass.getSimpleName else s"${cause.getClass.getSimpleName}: $message"
    if line.length <= 120 then line else line.take(117) + "..."
  }
}
