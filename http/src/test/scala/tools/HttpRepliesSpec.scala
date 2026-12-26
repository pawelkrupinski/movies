package tools

import java.net.http.{HttpConnectTimeoutException, HttpTimeoutException}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration
import java.util.concurrent.CancellationException

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

class HttpRepliesSpec extends AnyFlatSpec with Matchers {

  private val url = "https://api.example.test/items?api_key=SECRET&q=1"

  private def replies(logged: LoggedLines, getFailures: GetFailures = GetFailures.WarnedHere) =
    new HttpReplies(logged.logger, _ => Duration.ofMillis(30000), _ => Duration.ofMillis(5500), getFailures)

  private def ok(text: String, headers: Map[String, List[String]]) = StubHttpResponse(200, text.getBytes(UTF_8), headers)

  "a 2xx reply" should "decode to its body, and 200 and 299 are in the range while 199 and 300 are not" in {
    val logged = new LoggedLines
    val r      = replies(logged)
    r.body("GET", url, StubHttpResponse(200, "żółw".getBytes(UTF_8))) shouldBe "żółw"
    r.body("GET", url, StubHttpResponse(299, "x".getBytes(UTF_8))) shouldBe "x"
    an[HttpStatusException] should be thrownBy r.body("GET", url, StubHttpResponse(199, Array.emptyByteArray))
    an[HttpStatusException] should be thrownBy r.body("GET", url, StubHttpResponse(300, Array.emptyByteArray))
    r.bytes(url, StubHttpResponse(200, Array[Byte](1, 2))).toList shouldBe List[Byte](1, 2)
    r.bytes(url, StubHttpResponse(299, Array[Byte](3))).toList shouldBe List[Byte](3)
    an[HttpStatusException] should be thrownBy r.bytes(url, StubHttpResponse(199, Array.emptyByteArray))
    thePoint {
      an[HttpStatusException] should be thrownBy r.bytes(url, StubHttpResponse(300, Array.emptyByteArray))
    }
  }

  it should "carry its Content-Type, its headers lower-cased and the URL it was served from" in {
    val r     = replies(new LoggedLines)
    val reply = r.reply("GET", url, ok("b", Map("Content-Type" -> List("text/html"), "X-Thing" -> List("a", "b"))))
    reply.body shouldBe "b"
    reply.contentType shouldBe Some("text/html")
    reply.headers("x-thing") shouldBe List("a", "b")
    reply.finalUrl shouldBe Some("https://example.test/served")
  }

  "a refused status" should "throw a typed failure carrying the status, Retry-After and headers, redacted in the log" in {
    val logged  = new LoggedLines
    val refused = StubHttpResponse(429, Array.emptyByteArray, Map("Retry-After" -> List("7"), "X-Why" -> List("slow")))
    val thrown  = the[HttpStatusException] thrownBy replies(logged).body("POST", url, refused)
    thrown.code shouldBe 429
    thrown.method shouldBe "POST"
    thrown.url shouldBe url
    thrown.retryAfter shouldBe Some(7.seconds)
    thrown.headers("x-why") shouldBe List("slow")
    logged.lines shouldBe List("warn" -> s"HTTP 429 from POST ${RedactedUrl(url)} (blocked/throttled)")
    thePoint {
      logged.lines.map(_._2).mkString should not include "SECRET"
    }
  }

  it should "read Retry-After as an HTTP-date against the reply's own Date" in {
    val refused = StubHttpResponse(503, Array.emptyByteArray,
      Map("Retry-After" -> List("Fri, 31 Dec 1999 23:59:50 GMT"), "Date" -> List("Fri, 31 Dec 1999 23:59:20 GMT")))
    (the[HttpStatusException] thrownBy replies(new LoggedLines).body("GET", url, refused)).retryAfter shouldBe Some(30.seconds)
    (the[HttpStatusException] thrownBy replies(new LoggedLines).bytes(url, refused)).retryAfter shouldBe Some(30.seconds)
  }

  it should "log a server error at WARN, 499 and 500 either side of the line" in {
    val logged = new LoggedLines
    val r      = replies(logged)
    an[HttpStatusException] should be thrownBy r.body("GET", url, StubHttpResponse(500, Array.emptyByteArray))
    an[HttpStatusException] should be thrownBy r.body("GET", url, StubHttpResponse(499, Array.emptyByteArray))
    logged.lines shouldBe List(
      "warn"  -> s"HTTP 500 from GET ${RedactedUrl(url)} (server-side)",
      "debug" -> s"HTTP 499 from GET ${RedactedUrl(url)}")
  }

  it should "warn on 403 and 429 only; any other 4xx is a DEBUG line" in {
    val logged = new LoggedLines
    val r      = replies(logged)
    Seq(403, 404, 429, 401, 428, 402).foreach(code =>
      an[HttpStatusException] should be thrownBy r.body("GET", url, StubHttpResponse(code, Array.emptyByteArray)))
    logged.lines.map((level, text) => level -> text.split(' ')(1)) shouldBe
      List("warn" -> "403", "debug" -> "404", "warn" -> "429", "debug" -> "401", "debug" -> "428", "debug" -> "402")
    logged.at("debug").head shouldBe s"HTTP 404 from GET ${RedactedUrl(url)}"
  }

  it should "log a GET's server error at DEBUG when the retry above warns, and a POST's at WARN" in {
    val logged = new LoggedLines
    val r      = replies(logged, GetFailures.WarnedByRetryAbove)
    an[HttpStatusException] should be thrownBy r.body("GET", url, StubHttpResponse(503, Array.emptyByteArray))
    an[HttpStatusException] should be thrownBy r.body("POST", url, StubHttpResponse(503, Array.emptyByteArray))
    logged.lines.map(_._1) shouldBe List("debug", "warn")
  }

  "a transport failure" should "be logged then rethrown, naming its kind: a request timeout, a connect timeout, anything else" in {
    val logged = new LoggedLines
    val r      = replies(logged)
    a[HttpTimeoutException] should be thrownBy r.sentLogged("GET", url, throw new HttpTimeoutException("slow"))
    a[HttpConnectTimeoutException] should be thrownBy r.sentLogged("GET", url, throw new HttpConnectTimeoutException("no route"))
    an[java.io.IOException] should be thrownBy r.sentLogged("GET", url, throw new java.io.IOException("reset"))
    thePoint {
      logged.lines shouldBe List(
        "warn" -> s"HTTP GET ${RedactedUrl(url)} timed out after 30s (service not responding)",
        "warn" -> s"HTTP GET ${RedactedUrl(url)}: connect (TCP + TLS handshake) timed out after 5500ms",
        "warn" -> s"HTTP GET ${RedactedUrl(url)} failed: IOException: reset")
    }
  }

  it should "show a whole-second budget in seconds and any other in milliseconds" in {
    val r = new HttpReplies(new LoggedLines().logger, _ => Duration.ofMillis(1000), _ => Duration.ofMillis(1001), GetFailures.WarnedHere)
    r.failureLine("GET", "https://a.test/", new HttpTimeoutException("x")) should include("timed out after 1s ")
    r.failureLine("GET", "https://a.test/", new HttpConnectTimeoutException("x")) should endWith("timed out after 1001ms")
  }

  it should "stay DEBUG when its caller abandoned the call" in {
    val logged = new LoggedLines
    val r      = replies(logged)
    an[InterruptedException] should be thrownBy r.sentLogged("GET", url, throw new InterruptedException("stop"))
    a[CancellationException] should be thrownBy r.sentLogged("GET", url, throw new CancellationException("cut"))
    logged.lines shouldBe List.fill(2)("debug" -> s"HTTP GET ${RedactedUrl(url)} cancelled by its caller")
  }

  it should "log a GET's recoverable failure at DEBUG under the retry, but a POST's, and an unrecoverable GET's, at WARN" in {
    val logged = new LoggedLines
    val r      = replies(logged, GetFailures.WarnedByRetryAbove)
    r.failed("GET", url, new HttpTimeoutException("slow"))
    r.failed("POST", url, new HttpTimeoutException("slow"))
    r.failed("GET", url, new IllegalStateException("bug"))
    logged.lines.map(_._1) shouldBe List("debug", "warn", "warn")
    val here = new LoggedLines
    replies(here).failed("GET", url, new HttpTimeoutException("slow"))
    here.lines.map(_._1) shouldBe List("warn")
  }
}
