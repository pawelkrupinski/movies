package tools

import java.io.{FileNotFoundException, IOException, InterruptedIOException}
import java.net.{ConnectException, SocketException, UnknownHostException}
import java.net.http.{HttpConnectTimeoutException, HttpTimeoutException}
import java.util.concurrent.{CancellationException, CompletionException, ExecutionException}
import javax.net.ssl.SSLException

import scala.concurrent.duration.*
import scala.util.control.NonFatal

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.MonitoringHttpFetch
import services.lookupfill.{LookupFillLiveFetch, LookupGap}

/** The six failure classifiers as they stood before [[HttpFailureKinds]] (frozen copies, verbatim but for their
 *  names), against each layer's decision over the one classifier now: every status with and without `Retry-After`,
 *  every exception type the wire throws, untyped `HTTP nnn` messages and wrapped failures must decide alike. Dropped
 *  once the proof has run, as the frozen readers before it were. */
class HttpFailureKindsEquivalenceSpec extends AnyFlatSpec with Matchers {

  private object Frozen {
    def isRateLimit(e: Throwable): Boolean = e match {
      case s: HttpStatusException => s.code == 429 || (s.code == 503 && s.retryAfter.isDefined)
      case _                      => false
    }

    def recoverable(e: Throwable): Boolean = e match {
      case s: HttpStatusException  => s.code >= 500 && !isRateLimit(s)
      case _: CircuitOpenException | _: java.io.FileNotFoundException => false
      case _: java.io.IOException  => true
      case _                       => false
    }

    private def throttledIsOverload(e: Throwable): Boolean = e match {
      case _: CircuitOpenException               => false
      case s: HttpStatusException                => s.code == 502 || s.code == 503 || s.code == 504
      case _: java.net.http.HttpTimeoutException => true
      case _                                     => false
    }

    private def throttledIsAnswer(failure: Throwable): Boolean = failure match {
      case e: HttpStatusException => e.code == 404
      case _                      => false
    }

    /** The catch arms of the gate's `attempt`, in their order. */
    def throttled(e: Throwable): String = e match {
      case e: HttpStatusException if isRateLimit(e) => s"retry ${e.code} ${e.retryAfter}"
      case NonFatal(e) if throttledIsOverload(e)     => "gate"
      case NonFatal(e) if throttledIsAnswer(e)       => "answered"
      case NonFatal(_)                               => "failed"
      case _                                         => "uncaught"
    }

    def lookupFillIsOverload(e: Throwable): Boolean = e match {
      case s: HttpStatusException          => s.code == 429 || s.code >= 500
      case _: CircuitOpenException         => true
      case _: java.io.FileNotFoundException => false
      case _: java.io.IOException          => true
      case _                               => false
    }

    private def monitoringIsFailure(e: Throwable): Boolean = e match {
      case _: IOException         => true
      case e: HttpStatusException => e.code >= 500 || e.code == 403 || e.code == 429
      case e: RuntimeException    => Option(e.getMessage).exists(_.matches("HTTP (5\\d\\d|403|429) .*"))
      case _                      => false
    }

    def monitoringSample(e: Throwable): String =
      if (CallerCancelled(e)) "unsampled" else if (monitoringIsFailure(e)) "down" else "up"

    private val Named4xx: Map[Int, String] = Map(400 -> HttpOutcome.Http400, 401 -> HttpOutcome.Http401,
      403 -> HttpOutcome.Http403, 404 -> HttpOutcome.Http404, 410 -> HttpOutcome.Http410, 429 -> HttpOutcome.Http429)

    private def byStatus(code: Int): String =
      if (code >= 400 && code < 500) Named4xx.getOrElse(code, HttpOutcome.Http4xx)
      else if (code >= 500 && code < 600) HttpOutcome.Http5xx
      else HttpOutcome.Other

    def outcome(t: Throwable): String = t match {
      case _ if CallerCancelled(t)                => HttpOutcome.Cancelled
      case e: HttpStatusException                 => byStatus(e.code)
      case e: EgressProviderException             => byStatus(e.providerStatus)
      case _: java.net.http.HttpTimeoutException => HttpOutcome.Timeout
      case _: java.io.IOException                => HttpOutcome.ConnectionError
      case _                                      => HttpOutcome.Other
    }

    def isTripWorthy(e: Throwable): Boolean = e match {
      case s: HttpStatusException                 => s.code >= 500 || s.code == 429 || s.code == 403
      case _: java.net.http.HttpTimeoutException  => true
      case _: java.io.IOException                 => true
      case _                                      => false
    }

    def failingPage(url: String, cause: Throwable): Option[String] = cause match {
      case s: HttpStatusException if s.code >= 500 || s.code == 403 => Some(url)
      case _                                       => None
    }
  }

  /** Each layer's decision now, in the frozen copies' vocabulary. */
  private object Now {
    def throttled(e: Throwable): String = e match {
      case NonFatal(e) => ThrottledHttpFetch.responseTo(HttpFailureKinds.of(e)) match {
        case ThrottledHttpFetch.Response.PauseAndRetry(code, retryAfter) => s"retry $code $retryAfter"
        case ThrottledHttpFetch.Response.GateAndFail                     => "gate"
        case ThrottledHttpFetch.Response.Answered                        => "answered"
        case ThrottledHttpFetch.Response.Fail                            => "failed"
      }
      case _ => "uncaught"
    }

    def monitoringSample(e: Throwable): String = MonitoringHttpFetch.sampleOf(HttpFailureKinds.of(e)) match {
      case MonitoringHttpFetch.Sample.Unsampled => "unsampled"
      case MonitoringHttpFetch.Sample.Down      => "down"
      case MonitoringHttpFetch.Sample.Up        => "up"
    }
  }

  private val Url = "https://api.themoviedb.org/3/movie/1?api_key=k"

  private val statuses: Seq[Int] =
    Seq(-1, 0, 100, 200, 204, 301, 304, 399, 400, 401, 402, 403, 404, 405, 409, 410, 418, 422, 429, 451, 499,
      500, 501, 502, 503, 504, 505, 507, 520, 529, 599, 600, 999)

  private val statusFailures: Seq[Throwable] = for {
    code       <- statuses
    retryAfter <- Seq(None, Some(5.seconds), Some(0.seconds))
  } yield new HttpStatusException(code, "GET", Url, retryAfter)

  private val untypedMessages: Seq[String] =
    Seq("HTTP 503 for GET https://example.com", "HTTP 500 x", "HTTP 599 y", "HTTP 600 y", "HTTP 404 for GET x",
      "HTTP 403 for GET x", "HTTP 429 for GET x", "HTTP 401 for GET x", "HTTP 503", "HTTP 503x", "xHTTP 503 y",
      "HTTP 503 a\nb", "HTTP 5031 y", "http 503 y", "Zyte http=503 for https://x", "")

  private val plainFailures: Seq[Throwable] = Seq(
    new IOException("Connection refused"), new ConnectException("refused"), new UnknownHostException("nowhere"),
    new SocketException("reset"), new SSLException("handshake"), new HttpTimeoutException("request timed out"),
    new HttpConnectTimeoutException("connect timed out"), new FileNotFoundException("no fixture"),
    new CircuitOpenException("api.themoviedb.org", 30000L), new CircuitOpenException("x", 1L, Some("HTTP 503 for GET x")),
    new IOException("HERMETIC: no recorded fixture") with NeverSent, new InterruptedIOException("interrupted"),
    new IOException("HTTP 503 for GET x"), new InterruptedException("stop"), new CancellationException("cancelled"),
    new CancellationException("HTTP 503 for GET x"), new UnexpectedBodyException(Url, "not JSON", "<html>"),
    new LookupGap("deferred: x"), new IllegalArgumentException("bad json"), new IllegalStateException("HTTP 502 x"),
    new RuntimeException(null: String), new Exception("HTTP 503 for GET x"), new Error("HTTP 503 for GET x"),
    new StackOverflowError(), new NullPointerException())

  private val providerFailures: Seq[Throwable] = for {
    code    <- Seq(200, 403, 404, 410, 429, 500, 503, 520)
    message <- Seq(s"Zyte http=$code for https://x", s"HTTP $code for GET x", "HTTP 503 for GET x", "HTTP 404 x")
  } yield new EgressProviderException(code, message)

  private val unwrapped: Seq[Throwable] =
    statusFailures ++ untypedMessages.map(new RuntimeException(_)) ++ plainFailures ++ providerFailures

  private val wrapped: Seq[Throwable] =
    unwrapped.filter(NonFatal(_)).flatMap(e => Seq(new CompletionException(e), new ExecutionException(e))) ++
      Seq(new CompletionException("HTTP 503 for GET x", new IOException("x")), new CompletionException(null, null))

  private val failures = unwrapped ++ wrapped

  private def show(e: Throwable): String =
    s"${e.getClass.getName}(${Option(e.getMessage).getOrElse("null")})" + (e match {
      case s: HttpStatusException => s" retryAfter=${s.retryAfter}"
      case _                      => ""
    })

  "every layer's decision over HttpFailureKinds" should "agree with its frozen classifier on every failure" in {
    failures.size should be > 300
    failures.foreach { e =>
      withClue(s"${show(e)}: ") {
        withClue("isRateLimit ")(HttpStatusException.isRateLimit(e) shouldBe Frozen.isRateLimit(e))
        withClue("recoverable ")(RetryingHttpFetch.recoverable(e) shouldBe Frozen.recoverable(e))
        withClue("throttled ")(Now.throttled(e) shouldBe Frozen.throttled(e))
        withClue("lookup fill ")(LookupFillLiveFetch.isOverload(e) shouldBe Frozen.lookupFillIsOverload(e))
        withClue("uptime ")(Now.monitoringSample(e) shouldBe Frozen.monitoringSample(e))
        withClue("outcome ")(HttpOutcome.classify(e) shouldBe Frozen.outcome(e))
        withClue("trip ")(HostFailure.isTripWorthy(e) shouldBe Frozen.isTripWorthy(e))
        withClue("page ")(HostFailure.failingPage(Url, e) shouldBe Frozen.failingPage(Url, e))
      }
    }
  }

  it should "be caught breaking: a frozen classifier read one status otherwise disagrees" in {
    // The comparison must be able to fail: a 500 read as an overload (the gate's deliberate exclusion) is caught.
    val misread = (e: Throwable) => e match {
      case s: HttpStatusException if s.code == 500 => "gate"
      case other                                   => Frozen.throttled(other)
    }
    failures.exists(e => Now.throttled(e) != misread(e)) shouldBe true
  }
}
