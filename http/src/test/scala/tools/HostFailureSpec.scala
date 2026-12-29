package tools

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

class HostFailureSpec extends AnyFlatSpec with Matchers {

  private val url = "https://host.test/page"

  private def status(code: Int, retryAfter: Option[FiniteDuration] = None) = new HttpStatusException(code, "GET", url, retryAfter)

  "describe" should "name the type alone when there is no message, null or empty" in {
    HostFailure.describe(new java.io.IOException()) shouldBe "IOException"
    HostFailure.describe(new java.io.IOException("")) shouldBe "IOException"
  }

  it should "give the type and message, and keep a line of exactly 120 characters whole" in {
    HostFailure.describe(new java.io.IOException("reset")) shouldBe "IOException: reset"
    val whole = "IOException: " + "x" * 107
    whole.length shouldBe 120
    HostFailure.describe(new java.io.IOException("x" * 107)) shouldBe whole
  }

  it should "cut a longer line to its first 117 characters and an ellipsis" in {
    val described = HostFailure.describe(new java.io.IOException("x" * 108))
    thePoint {
      described shouldBe ("IOException: " + "x" * 104 + "...")
      described.length shouldBe 120
    }
  }

  "failingPage" should "name the URL for a server error, a 403 and a 503 that says when to come back" in {
    HostFailure.failingPage(url, status(500)) shouldBe Some(url)
    HostFailure.failingPage(url, status(403)) shouldBe Some(url)
    HostFailure.failingPage(url, status(503, Some(5.seconds))) shouldBe Some(url)
  }

  it should "name none for a 429, which is the host's, or a lost connection" in {
    HostFailure.failingPage(url, status(429, Some(5.seconds))) shouldBe None
    HostFailure.failingPage(url, status(429)) shouldBe None
    HostFailure.failingPage(url, new java.net.ConnectException("refused")) shouldBe None
  }
}
