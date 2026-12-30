package tools

import java.net.http.HttpTimeoutException
import java.time.Duration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The level each failed exchange is logged at, and the line it says: a 5xx and a 403 / 429 WARN, any other status DEBUG,
 *  and a GET's recoverable failure DEBUG only while the retry above warns for it. The levels are what an operator's
 *  filter sees, so a spec holds them. */
class HttpRepliesLogLevelsSpec extends AnyFlatSpec with Matchers {

  private val url     = "https://api.example.test/items?api_key=SECRET&q=1"
  private val safeUrl = RedactedUrl(url)

  /** Replies on a logger of their own, and the lines `body` makes them log (level, text). */
  private def logged(getFailures: GetFailures)(body: HttpReplies => Unit): List[(String, String)] = {
    val name    = s"HttpRepliesLogLevelsSpec.${java.util.UUID.randomUUID()}"
    val replies = new HttpReplies(play.api.Logger(name), _ => Duration.ofMillis(30000), _ => Duration.ofMillis(5500), getFailures)
    ClassLog.named(name).addedBy("")(body(replies))
  }

  private def refused(code: Int, method: String = "GET", getFailures: GetFailures = GetFailures.WarnedHere): List[(String, String)] =
    logged(getFailures)(r => scala.util.Try(r.body(method, url, StubHttpResponse(code, Array.emptyByteArray))))

  "a refused status" should "warn from 500 up, naming its method and its redacted URL" in {
    refused(500) shouldBe List("warn" -> s"HTTP 500 from GET $safeUrl (server-side)")
    refused(503, "POST") shouldBe List("warn" -> s"HTTP 503 from POST $safeUrl (server-side)")
    refused(499) shouldBe List("debug" -> s"HTTP 499 from GET $safeUrl")
  }

  it should "warn for a block or a throttle, and only debug any other 4xx" in {
    refused(403) shouldBe List("warn" -> s"HTTP 403 from GET $safeUrl (blocked/throttled)")
    refused(429) shouldBe List("warn" -> s"HTTP 429 from GET $safeUrl (blocked/throttled)")
    refused(404) shouldBe List("debug" -> s"HTTP 404 from GET $safeUrl")
    thePoint {
      refused(402) shouldBe List("debug" -> s"HTTP 402 from GET $safeUrl")
    }
  }

  it should "log a GET's server error at debug only while the retry above warns for the call" in {
    refused(500, getFailures = GetFailures.WarnedByRetryAbove) shouldBe List("debug" -> s"HTTP 500 from GET $safeUrl (server-side)")
    refused(500, "POST", GetFailures.WarnedByRetryAbove) shouldBe List("warn" -> s"HTTP 500 from POST $safeUrl (server-side)")
    refused(500, getFailures = GetFailures.WarnedHere) shouldBe List("warn" -> s"HTTP 500 from GET $safeUrl (server-side)")
  }

  "a transport failure" should "log at debug a recoverable GET the retry above warns for, and at warn every other" in {
    def failed(method: String, getFailures: GetFailures, error: Throwable) =
      logged(getFailures)(r => scala.util.Try(r.sentLogged(method, url, throw error)))
    val timeout = new HttpTimeoutException("slow")
    failed("GET", GetFailures.WarnedByRetryAbove, timeout) shouldBe
      List("debug" -> s"HTTP GET $safeUrl timed out after 30s (service not responding)")
    failed("POST", GetFailures.WarnedByRetryAbove, timeout) shouldBe
      List("warn" -> s"HTTP POST $safeUrl timed out after 30s (service not responding)")
    failed("GET", GetFailures.WarnedHere, timeout) shouldBe
      List("warn" -> s"HTTP GET $safeUrl timed out after 30s (service not responding)")
    thePoint {
      failed("GET", GetFailures.WarnedByRetryAbove, new IllegalStateException("odd")) shouldBe
        List("warn" -> s"HTTP GET $safeUrl failed: IllegalStateException: odd")
    }
  }

  it should "say a read its caller abandoned was cut, at debug, never blaming the host with a warning" in {
    val cut = logged(GetFailures.WarnedHere)(r => scala.util.Try(r.sentLogged("GET", url, throw new java.util.concurrent.CancellationException("cut"))))
    cut shouldBe List("debug" -> s"HTTP GET $safeUrl cancelled by its caller")
  }
}
