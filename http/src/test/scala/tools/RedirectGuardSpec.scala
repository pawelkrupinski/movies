package tools

import java.net.URI
import java.net.http.HttpRequest
import java.net.http.HttpRequest.BodyPublishers

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

class RedirectGuardSpec extends AnyFlatSpec with Matchers {

  private val local: String => Boolean = host => host == "127.0.0.1" || host == "::1"

  private def get(url: String): HttpRequest =
    HttpRequest.newBuilder(URI.create(url)).header("Content-Type", "text/plain").header("Accept", "a/b").build()

  private def post(url: String): HttpRequest =
    HttpRequest.newBuilder(URI.create(url)).header("Content-Type", "text/plain").header("Accept", "a/b")
      .POST(BodyPublishers.ofString("payload")).build()

  private def answer(code: Int, location: String) = StubHttpResponse(code, Array.emptyByteArray, Map("Location" -> List(location)))

  private def next(request: HttpRequest, code: Int, location: String, hops: Int = 0): Option[HttpRequest] =
    RedirectGuard.next(request, answer(code, location), hops, local)

  "a redirect" should "be followed, a relative Location resolved against the request" in {
    next(get("https://a.test/x/y"), 302, "/z").map(_.uri().toString) shouldBe Some("https://a.test/z")
    next(get("https://a.test/x"), 308, "https://b.test/p").map(_.uri().toString) shouldBe Some("https://b.test/p")
  }

  it should "end the chain on any other status, or without a Location" in {
    next(get("https://a.test/"), 200, "/z") shouldBe None
    next(get("https://a.test/"), 304, "/z") shouldBe None
    RedirectGuard.next(get("https://a.test/"), StubHttpResponse(302, Array.emptyByteArray), 0, local) shouldBe None
    next(get("https://a.test/"), 302, "  ") shouldBe None
  }

  it should "not follow a downgrade from https to http, but follow http to http, https to https and http to https" in {
    next(get("https://a.test/"), 302, "http://a.test/p") shouldBe None
    next(get("http://a.test/"), 302, "http://a.test/p").map(_.uri().toString) shouldBe Some("http://a.test/p")
    next(get("https://a.test/"), 302, "https://a.test/p").map(_.uri().toString) shouldBe Some("https://a.test/p")
    next(get("http://a.test/"), 302, "https://a.test/p").map(_.uri().toString) shouldBe Some("https://a.test/p")
  }

  it should "be followed up to the last hop allowed and refused past it, saying so" in {
    next(get("https://a.test/"), 302, "/z", hops = RedirectGuard.MaxHops - 1) should not be empty
    val refused = the[RefusedRedirectException] thrownBy next(get("https://a.test/"), 302, "/z", hops = RedirectGuard.MaxHops)
    refused.getMessage shouldBe "HTTP 302 for GET https://a.test/ redirected to https://a.test/z, refused: more than 5 redirects"
    a[RefusedRedirectException] should be thrownBy next(get("https://a.test/"), 302, "/z", hops = RedirectGuard.MaxHops + 1)
  }

  "the next request" should "become a GET without its body or Content-Type after a 303, or a 301/302 answering a POST" in {
    Seq(303, 301, 302).foreach { code =>
      val followed = next(post("https://a.test/"), code, "/z").get
      followed.method() shouldBe "GET"
      followed.bodyPublisher().isPresent shouldBe false
      followed.headers().firstValue("Content-Type").isPresent shouldBe false
      followed.headers().firstValue("Accept").orElse("") shouldBe "a/b"
    }
    val afterGet = next(get("https://a.test/"), 303, "/z").get
    afterGet.method() shouldBe "GET"
    afterGet.headers().firstValue("Content-Type").isPresent shouldBe false
  }

  it should "keep a POST's method, body and headers after a 307 or 308, and a GET's headers after a 301 or 302" in {
    Seq(307, 308).foreach { code =>
      val followed = next(post("https://a.test/"), code, "/z").get
      followed.method() shouldBe "POST"
      followed.bodyPublisher().isPresent shouldBe true
      followed.headers().firstValue("Content-Type").orElse("") shouldBe "text/plain"
    }
    Seq(301, 302, 307).foreach { code =>
      val followed = next(get("https://a.test/"), code, "/z").get
      followed.method() shouldBe "GET"
      thePoint {
        followed.headers().firstValue("Content-Type").orElse("") shouldBe "text/plain"
      }
    }
  }

  "a hop onto a local address" should "be refused, naming the address, the IPv6 brackets stripped" in {
    val refused = the[RefusedRedirectException] thrownBy next(get("https://a.test/"), 301, "http://127.0.0.1/admin")
    refused.getMessage should endWith("refused: 127.0.0.1 is a local address")
    (the[RefusedRedirectException] thrownBy next(get("https://a.test/"), 302, "http://[::1]/x")).getMessage should endWith("refused: ::1 is a local address")
    (the[RefusedRedirectException] thrownBy next(get("https://a.test/"), 302, "http://LOCALHOST/x")).getMessage should endWith("refused: localhost is a local address")
    (the[RefusedRedirectException] thrownBy next(get("https://a.test/"), 302, "http://api.localhost/x")).getMessage should endWith("refused: api.localhost is a local address")
  }

  it should "be allowed when the request was already on that host, and when the target is no local literal" in {
    RedirectGuard.refusal(URI.create("http://127.0.0.1/a"), URI.create("http://127.0.0.1/b"), local) shouldBe None
    RedirectGuard.refusal(URI.create("http://LOCALHOST/a"), URI.create("http://localhost/b"), local) shouldBe None
    RedirectGuard.refusal(URI.create("https://a.test/"), URI.create("https://public.test/b"), local) shouldBe None
    RedirectGuard.refusal(URI.create("https://a.test/"), URI.create("mailto:someone@a.test"), local) shouldBe None
  }

  it should "be refused when the request had no host to be already on" in {
    RedirectGuard.refusal(URI.create("file:///tmp/x"), URI.create("http://127.0.0.1/b"), local) shouldBe Some("127.0.0.1 is a local address")
  }
}
