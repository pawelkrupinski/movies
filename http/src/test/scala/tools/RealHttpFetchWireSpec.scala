package tools

import java.util.UUID
import java.util.concurrent.CompletionException

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** What a [[RealHttpFetch]] puts on the wire by default, and the verb it names in what it throws and logs. */
class RealHttpFetchWireSpec extends AnyFlatSpec with Matchers {

  private val log      = ClassLog.of(classOf[RealHttpFetch])
  private val http     = new RealHttpFetch()
  private val Browser  = "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"

  "a GET" should "carry a browser's identity, the Polish language preference and gzip" in {
    val headers = http.buildRequest("https://a.test/x").headers()
    headers.allValues("User-Agent") should contain only Browser
    headers.allValues("Accept-Language") should contain only "pl-PL,pl;q=0.9,en-US;q=0.8,en;q=0.7"
    headers.allValues("Accept-Encoding") should contain only "gzip"
  }

  "a POST" should "carry its content type, a browser's identity and gzip, and no language preference" in {
    val request = http.postRequest("https://a.test/x", "{}", "application/graphql")
    val headers = request.headers()
    thePoint {
      headers.allValues("Content-Type") should contain only "application/graphql"
      headers.allValues("User-Agent") should contain only Browser
      headers.allValues("Accept-Encoding") should contain only "gzip"
      headers.firstValue("Accept-Language").isPresent shouldBe false
      request.method() shouldBe "POST"
    }
  }

  "a refused status" should "name the verb that was sent, whichever way it was asked" in {
    AnsweringHttpServer.answering(403, "no", Map.empty) { server =>
      val url   = server.toString
      def verbOf(ask: => Any): String = (the[Throwable] thrownBy ask) match {
        case e: HttpStatusException => e.method
        case e: CompletionException => e.getCause.asInstanceOf[HttpStatusException].method
        case other                  => throw other
      }
      verbOf(http.get(url)) shouldBe "GET"
      verbOf(http.get(url, Map("X" -> "y"))) shouldBe "GET"
      verbOf(http.getReply(url, Map.empty)) shouldBe "GET"
      verbOf(http.getAsync(url).join()) shouldBe "GET"
      verbOf(http.post(url, "b", "text/plain")) shouldBe "POST"
      verbOf(http.post(url, "b", "text/plain", Map("X" -> "y"))) shouldBe "POST"
      verbOf(http.postReply(url, "b", "text/plain")) shouldBe "POST"
      verbOf(http.getBytes(url)) shouldBe "GET"
    }
  }

  "a transport failure" should "be logged under the verb that was sent" in {
    val closed = s"http://127.0.0.1:1/${UUID.randomUUID()}"
    an[java.io.IOException] should be thrownBy http.get(closed)
    an[java.io.IOException] should be thrownBy http.post(closed + "-post", "b", "text/plain")
    an[java.io.IOException] should be thrownBy http.postReply(closed + "-reply", "b", "text/plain")
    a[CompletionException] should be thrownBy http.getAsync(closed + "-async").join()
    val lines = log.about(closed).map(_._2)
    thePoint {
      lines.filter(_.startsWith("HTTP GET ")) should have size 2
      lines.filter(_.startsWith("HTTP POST ")) should have size 2
    }
  }
}
