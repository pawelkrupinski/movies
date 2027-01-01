package tools

import java.net.http.{HttpConnectTimeoutException, HttpTimeoutException}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration
import java.util.concurrent.CancellationException

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

class HttpRepliesSpec extends AnyFlatSpec with Matchers {

  private val url = "https://api.example.test/items?api_key=SECRET&q=1"

  private def replies(getFailures: GetFailures = GetFailures.WarnedHere) =
    new HttpReplies(play.api.Logger("HttpRepliesSpec"), _ => Duration.ofMillis(30000), _ => Duration.ofMillis(5500), getFailures)

  private def ok(text: String, headers: Map[String, List[String]]) = StubHttpResponse(200, text.getBytes(UTF_8), headers)

  "a 2xx reply" should "decode to its body, and 200 and 299 are in the range while 199 and 300 are not" in {
    val r = replies()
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
    val r     = replies()
    val reply = r.reply("GET", url, ok("b", Map("Content-Type" -> List("text/html"), "X-Thing" -> List("a", "b"))))
    reply.body shouldBe "b"
    reply.contentType shouldBe Some("text/html")
    reply.headers("x-thing") shouldBe List("a", "b")
    reply.finalUrl shouldBe Some("https://example.test/served")
  }

  it should "be rethrown as it was when a retry above is the one to warn about it" in {
    an[java.io.IOException] should be thrownBy
      replies(GetFailures.WarnedByRetryAbove).sentLogged("GET", url, throw new java.io.IOException("reset"))
  }

  "a refused status" should "throw a typed failure carrying the status, Retry-After and headers" in {
    val refused = StubHttpResponse(429, Array.emptyByteArray, Map("Retry-After" -> List("7"), "X-Why" -> List("slow")))
    val thrown  = the[HttpStatusException] thrownBy replies().body("POST", url, refused)
    thrown.code shouldBe 429
    thrown.method shouldBe "POST"
    thrown.url shouldBe url
    thrown.retryAfter shouldBe Some(7.seconds)
    thePoint {
      thrown.headers("x-why") shouldBe List("slow")
    }
  }

  it should "read Retry-After as an HTTP-date against the reply's own Date" in {
    val refused = StubHttpResponse(503, Array.emptyByteArray,
      Map("Retry-After" -> List("Fri, 31 Dec 1999 23:59:50 GMT"), "Date" -> List("Fri, 31 Dec 1999 23:59:20 GMT")))
    (the[HttpStatusException] thrownBy replies().body("GET", url, refused)).retryAfter shouldBe Some(30.seconds)
    (the[HttpStatusException] thrownBy replies().bytes(url, refused)).retryAfter shouldBe Some(30.seconds)
  }

  "a transport failure" should "be rethrown as it was: a request timeout, a connect timeout, anything else" in {
    val r = replies()
    a[HttpTimeoutException] should be thrownBy r.sentLogged("GET", url, throw new HttpTimeoutException("slow"))
    a[HttpConnectTimeoutException] should be thrownBy r.sentLogged("GET", url, throw new HttpConnectTimeoutException("no route"))
    thePoint {
      an[java.io.IOException] should be thrownBy r.sentLogged("GET", url, throw new java.io.IOException("reset"))
    }
  }

  it should "show a whole-second budget in seconds and any other in milliseconds" in {
    val r = new HttpReplies(play.api.Logger("HttpRepliesSpec"), _ => Duration.ofMillis(1000), _ => Duration.ofMillis(1001), GetFailures.WarnedHere)
    r.failureLine("GET", "https://a.test/", new HttpTimeoutException("x")) should include("timed out after 1s ")
    r.failureLine("GET", "https://a.test/", new HttpConnectTimeoutException("x")) should endWith("timed out after 1001ms")
  }

  it should "rethrow an abandoned call as it was" in {
    val r = replies()
    an[InterruptedException] should be thrownBy r.sentLogged("GET", url, throw new InterruptedException("stop"))
    a[CancellationException] should be thrownBy r.sentLogged("GET", url, throw new CancellationException("cut"))
  }

  "a refused status" should "be logged as the host's failure from 500 up, as blocking or throttling for 403 and 429, and as ordinary below" in {
    HttpReplies.statusLogging(500) shouldBe StatusLogging.ServerSide
    HttpReplies.statusLogging(599) shouldBe StatusLogging.ServerSide
    HttpReplies.statusLogging(499) shouldBe StatusLogging.Ordinary
    HttpReplies.statusLogging(404) shouldBe StatusLogging.Ordinary
    HttpReplies.statusLogging(402) shouldBe StatusLogging.Ordinary
    HttpReplies.statusLogging(403) shouldBe StatusLogging.BlockedOrThrottled
    HttpReplies.statusLogging(429) shouldBe StatusLogging.BlockedOrThrottled
    thePoint {
      HttpReplies.statusLogging(430) shouldBe StatusLogging.Ordinary
    }
  }

  "a failure's warning" should "be none for a call its caller cut, and left to the retry above only for a recoverable GET" in {
    val recoverable = new java.io.IOException("reset")
    val above       = GetFailures.WarnedByRetryAbove
    HttpReplies.failureLogging("GET", above, recoverable) shouldBe FailureLogging.WarnedByRetryAbove
    HttpReplies.failureLogging("POST", above, recoverable) shouldBe FailureLogging.Warned
    HttpReplies.failureLogging("GET", GetFailures.WarnedHere, recoverable) shouldBe FailureLogging.Warned
    HttpReplies.failureLogging("GET", above, new IllegalStateException("bug")) shouldBe FailureLogging.Warned
    HttpReplies.failureLogging("GET", above, new CancellationException("cut")) shouldBe FailureLogging.Cancelled
    HttpReplies.failureLogging("POST", GetFailures.WarnedHere, new InterruptedException("cut")) shouldBe FailureLogging.Cancelled
    thePoint {
      HttpReplies.failureLogging("GET", above, new HttpStatusException(503, "GET", url, None)) shouldBe FailureLogging.WarnedByRetryAbove
    }
  }

  "a failure's line" should "name the verb, the URL, and the exception's class and message when it is no timeout" in {
    replies().failureLine("POST", "https://a.test/x", new java.io.IOException("reset")) shouldBe "HTTP POST https://a.test/x failed: IOException: reset"
  }
}
