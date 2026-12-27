package tools

import java.util.concurrent.{CompletableFuture, CompletionException, ExecutionException}

/**
 * Tells a [[HttpTelemetry.Sink]] how every request through it ended: transparent, it returns or rethrows exactly what
 * its delegate did, and never retries, swallows or alters an outcome. The one decorator behind the worker's two meters
 * -- the outcome counter ([[OutcomeCounting]], innermost, one entry per wire attempt) and the uptime monitor
 * (`services.UptimeSampling`, outermost, one sample per call) -- which sit at opposite ends of the chain
 * (`modules.wiring.HttpWiring`) because they count different things; what they shared, the catch and an async
 * failure's unwrap, is written here once, and what a failure was is asked of [[HttpFailureKinds]] by the sink.
 *
 * Every synchronous member goes through the one [[ForwardingHttpFetch]] hook; the async fan-out reports on completion,
 * its failure unwrapped from the `CompletionException` (or `ExecutionException`) a future reports it in.
 */
final class HttpTelemetry(delegate: HttpFetch, sink: HttpTelemetry.Sink) extends ForwardingHttpFetch {

  protected def next(url: String): HttpFetch = delegate
  protected def around[T](url: String)(call: HttpFetch => T): T = sink.watch(url).fold(call(delegate)) { request =>
    val result = AnyThrowable.rethrownAfter(call(delegate))(failure => request.ended(Some(failure)))
    request.ended(None)
    result
  }

  override def getAsync(url: String): CompletableFuture[String] = sink.watch(url).fold(delegate.getAsync(url)) { request =>
    delegate.getAsync(url).whenComplete((_, failure) => request.ended(Option(failure).map(HttpTelemetry.unwrapped)))
  }

  /** A reply that was not the content asked for: the sink's to note, or passed on when the sink is not where it ends. */
  override def noteUnexpectedContent(url: String, answeredBy: List[String]): Unit =
    if !sink.noteUnexpectedContent(url) then delegate.noteUnexpectedContent(url, answeredBy)
}

object HttpTelemetry {
  /** Where one decorator's telemetry goes. */
  trait Sink {
    /** The sink's view of one request to `url`, taken before it is sent; none when the sink does not watch it. */
    def watch(url: String): Option[Request]

    /** Notes that `url` answered a page where content was asked; true when the note ends here, false to pass it on. */
    def noteUnexpectedContent(url: String): Boolean
  }

  /** One watched request. */
  trait Request {
    /** It ended, with `failure` or a reply. */
    def ended(failure: Option[Throwable]): Unit
  }

  /** The failure a future reports, out of the wrapper it reports it in. */
  def unwrapped(failure: Throwable): Throwable = failure match {
    case _: CompletionException | _: ExecutionException => Option(failure.getCause).getOrElse(failure)
    case _                                              => failure
  }
}

/**
 * Counts the outcome of every outbound HTTP attempt, classified by [[HttpOutcome]], into an [[HttpOutcomeRecorder]]
 * (the recorder [[HttpOutcomeRecorder.forRequest]] picks for the attempt's URL).
 *
 * Placement is load-bearing. Wire it INNERMOST -- directly around the leaf [[RealHttpFetch]], inside [[PacedHttpFetch]]
 * and the 429 gate -- because "every retry is one entry" only holds where each retry is a distinct call: the 429 retry
 * in `ThrottledHttpFetch` and the scraper-level `RetryWithBackoff` both re-invoke the chain, so each attempt passes
 * through here once. A circuit-breaker fast-fail never reaches the leaf, so it is correctly NOT counted as a wire
 * attempt.
 */
final class OutcomeCounting(recorder: HttpOutcomeRecorder) extends HttpTelemetry.Sink with play.api.Logging {
  def watch(url: String): Option[HttpTelemetry.Request] = {
    val attempt = recorder.forRequest(url)
    Some[HttpTelemetry.Request](failure => attempt.record(failure.fold(HttpOutcome.Success)(HttpOutcome.classify)))
  }

  /** The innermost counter is where the note ends: the leaf counts nothing, so this records it -- and says so at
   *  ERROR (CLAUDE.md, Log levels): a source answering a page where JSON was asked is a response in an unexpected
   *  format, which someone must act on, not a failure the code handles. */
  def noteUnexpectedContent(url: String): Boolean = {
    logger.error(s"HTTP ${RedactedUrl(url)} answered a page where JSON was asked (unexpected content)")
    recorder.forRequest(url).record(HttpOutcome.UnexpectedContent)
    true
  }
}
