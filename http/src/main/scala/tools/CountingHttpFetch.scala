package tools

import java.util.concurrent.CompletableFuture

/**
 * Counts the outcome of every outbound HTTP attempt, classified by
 * [[HttpOutcome]], into an [[HttpOutcomeRecorder]]. Transparent: it records and
 * then returns/re-throws exactly what the delegate did — it never retries,
 * swallows, or alters an outcome.
 *
 * Placement is load-bearing. Wire it INNERMOST — directly around the leaf
 * [[RealHttpFetch]], inside [[PacedHttpFetch]] and the 429 gate — because
 * "every retry is one entry" only holds where each retry is a distinct call:
 * the 429 retry in [[ThrottledHttpFetch]] and the scraper-level
 * `RetryWithBackoff` both re-invoke the chain, so each attempt passes through
 * here once. A circuit-breaker fast-fail never reaches the leaf, so it is
 * correctly NOT counted as a wire attempt.
 *
 * Every synchronous member is counted through the one [[ForwardingHttpFetch]] hook, into the
 * recorder [[HttpOutcomeRecorder.forRequest]] picks for the attempt's URL.
 */
class CountingHttpFetch(delegate: HttpFetch, recorder: HttpOutcomeRecorder) extends ForwardingHttpFetch with play.api.Logging {

  protected def next(url: String): HttpFetch = delegate
  protected def around[T](url: String)(call: HttpFetch => T): T = {
    val attempt = recorderFor(url)
    AnyThrowable.rethrownAfter {
      val result = call(delegate)
      attempt.record(HttpOutcome.Success)
      result
    }(thrown => attempt.record(HttpOutcome.classify(thrown)))
  }

  /** The innermost counter is where the hook ends: the leaf counts nothing, so this records itself -- and says so at
   *  ERROR (CLAUDE.md, Log levels): a source answering a page where JSON was asked is a response in an unexpected
   *  format, which someone must act on, not a failure the code handles. */
  override def noteUnexpectedContent(url: String, answeredBy: List[String]): Unit = {
    logger.error(s"HTTP ${RedactedUrl(url)} answered a page where JSON was asked (unexpected content)")
    recorderFor(url).record(HttpOutcome.UnexpectedContent)
  }

  /** The async fan-out records on completion. A `CompletableFuture` reports its
   *  failure wrapped in a `CompletionException`, so unwrap the cause before
   *  classifying; `whenComplete` is pass-through (it returns the same result /
   *  re-raises the same error). */
  override def getAsync(url: String): CompletableFuture[String] = {
    val attempt = recorderFor(url)
    delegate.getAsync(url).whenComplete { (_, err) =>
      Option(err) match {
        case None         => attempt.record(HttpOutcome.Success)
        case Some(failed) => attempt.record(HttpOutcome.classify(unwrap(failed)))
      }
    }
  }

  private def recorderFor(url: String): HttpOutcomeRecorder = recorder.forRequest(url)

  private def unwrap(t: Throwable): Throwable = t match {
    case _: java.util.concurrent.CompletionException | _: java.util.concurrent.ExecutionException =>
      Option(t.getCause).getOrElse(t)
    case _ => t
  }
}
