package tools

import java.io.{FileNotFoundException, IOException}
import java.net.ConnectException
import java.net.http.{HttpConnectTimeoutException, HttpTimeoutException}
import java.util.concurrent.{CancellationException, CompletionException}

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class HttpFailureKindsSpec extends AnyFlatSpec with Matchers {
  import HttpFailureKind.*

  private def status(code: Int, retryAfter: Option[FiniteDuration] = None): Throwable =
    new HttpStatusException(code, "GET", "https://example.com/x", retryAfter)

  private val table: Seq[(String, Throwable, HttpFailureKind)] = Seq(
    ("a 429", status(429), RateLimited(429, None)),
    ("a 429 saying when", status(429, Some(7.seconds)), RateLimited(429, Some(7.seconds))),
    ("a 503 saying when", status(503, Some(5.seconds)), RateLimited(503, Some(5.seconds))),
    ("a bare 503", status(503), Overloaded(503)),
    ("a 502", status(502), Overloaded(502)),
    ("a 504 saying when", status(504, Some(5.seconds)), Overloaded(504)),
    ("a 500", status(500), ServerError(500)),
    ("a 520", status(520), ServerError(520)),
    ("a status past 599", status(600), ServerError(600)),
    ("a 404", status(404), NotFound),
    ("a 410", status(410), Gone),
    ("a 403", status(403), Blocked),
    ("a 401", status(401), ClientError(401)),
    ("a 3xx surfaced as a failure", status(301), ClientError(301)),
    ("a paid egress provider's 429", new EgressProviderException(429, "Zyte http=429 for x"), ProviderRefused(429, None)),
    ("an open breaker", new CircuitOpenException("example.com", 1000L), CircuitOpen),
    ("a replayed fixture's miss", new FileNotFoundException("no fixture"), ReplayMiss),
    ("a request timeout", new HttpTimeoutException("timed out"), TimedOut),
    ("a connect timeout", new HttpConnectTimeoutException("connect timed out"), TimedOut),
    ("a refused connection", new ConnectException("refused"), ConnectionFailed),
    ("any other IO failure", new IOException("reset"), ConnectionFailed),
    ("an interrupted call", new InterruptedException("stop"), CallerCancelled),
    ("a cancelled exchange", new CancellationException("cancelled"), CallerCancelled),
    ("an unexpected body", new UnexpectedBodyException("https://example.com/x", "not JSON", "<html>"), UnexpectedContent),
    ("an untyped status message", new RuntimeException("HTTP 503 for GET https://example.com"), Unclassified(Some(503))),
    ("an untyped status across lines", new RuntimeException("HTTP 503 for\nGET"), Unclassified(None)),
    ("a checked failure reading as a status", new Exception("HTTP 503 for GET x"), Unclassified(None)),
    ("a parse failure", new IllegalArgumentException("bad json"), Unclassified(None)),
    ("a wrapped timeout, not looked through", new CompletionException(new HttpTimeoutException("x")), Unclassified(None))
  )

  for (what, failure, kind) <- table do
    "HttpFailureKinds.of" should s"name $what $kind" in {
      HttpFailureKinds.of(failure) shouldBe kind
    }

  "a kind's status" should "be the status the failure carries, the provider's own for a paid egress refusal" in {
    HttpFailureKinds.of(status(404)).status shouldBe Some(404)
    HttpFailureKinds.of(status(503, Some(1.second))).status shouldBe Some(503)
    HttpFailureKinds.of(new EgressProviderException(520, "HTTP 404 x")).status shouldBe Some(520)
    HttpFailureKinds.of(new RuntimeException("HTTP 503 for GET x")).status shouldBe None
    HttpFailureKinds.of(new IOException("reset")).status shouldBe None
  }

  // Each layer's own line, drawn from the kinds: the differences are deliberate and named.
  "each layer" should "read a 500, a bare 503, a 429, a 403, a 404 and an open breaker its own way" in {
    val failures = Seq(status(500), status(503), status(429), status(403), status(404), new CircuitOpenException("h", 1L))
    failures.map(RetryingHttpFetch.recoverable) shouldBe Seq(true, true, false, false, false, false)
    failures.map(HostFailure.isTripWorthy) shouldBe Seq(true, true, true, true, false, true)
    failures.map(HttpOutcome.classify) shouldBe
      Seq(HttpOutcome.Http5xx, HttpOutcome.Http5xx, HttpOutcome.Http429, HttpOutcome.Http403, HttpOutcome.Http404,
        HttpOutcome.ConnectionError)
  }
}
