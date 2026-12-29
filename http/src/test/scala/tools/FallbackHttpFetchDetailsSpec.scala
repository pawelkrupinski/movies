package tools

import java.io.IOException
import java.util.UUID
import java.util.concurrent.atomic.AtomicInteger

import clients.tools.{ConstantHttpFetch, FailingHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** What a fallback chain keys and throws, verb by verb, for each way of asking it. */
class FallbackHttpFetchDetailsSpec extends AnyFlatSpec with Matchers {

  private def uniqueUrl(label: String): String = s"https://details-spec.test/$label-${UUID.randomUUID()}"

  private def failing(message: String): HttpFetch = new FailingHttpFetch((_, _) => new IOException(message))

  private def chain(legs: (String, HttpFetch)*): FallbackHttpFetch = new FallbackHttpFetch(legs, SpecStopwatch.Frozen)

  "a chain" should "refuse to be built over no backend" in {
    the[IllegalArgumentException] thrownBy new FallbackHttpFetch(Nil, SpecStopwatch.Frozen) should have message
      "requirement failed: FallbackHttpFetch needs at least one backend"
  }

  it should "fail with every backend failed, each way of asking" in {
    val asks: Seq[(String, String, (HttpFetch, String) => Any)] = Seq(
      ("get", "get", (c, u) => c.get(u)),
      ("get", "get-headers", (c, u) => c.get(u, Map("a" -> "b"))),
      ("get", "get-reply", (c, u) => c.getReply(u, Map.empty)),
      ("getBytes", "bytes", (c, u) => c.getBytes(u)),
      ("post", "post", (c, u) => c.post(u, "body", "text/plain")),
      ("post", "post-headers", (c, u) => c.post(u, "body", "text/plain", Map("a" -> "b"))),
      ("post", "post-reply", (c, u) => c.postReply(u, "body", "text/plain")))
    thePoint {
      asks.foreach { (_, label, ask) =>
        an[AllBackendsFailedException] should be thrownBy ask(chain("first" -> failing("one down"), "second" -> failing("two down")), uniqueUrl(label))
      }
    }
  }

  "a chain whose legs end it on the origin's answer" should "rethrow that answer without asking the later legs" in {
    val url    = uniqueUrl("origin")
    var status = 500
    val asked  = new AtomicInteger(0)
    val first  = new ScriptedByUrlHttpFetch(u => throw new HttpStatusException(status, "GET", u, None))
    val second = new ScriptedByUrlHttpFetch(_ => { asked.incrementAndGet(); throw new IOException("direct down") })
    val subject = new FallbackHttpFetch(Seq("proxy" -> first, "direct" -> second), SpecStopwatch.Frozen, endsChain = FallbackHttpFetch.OriginAnswered)
    an[AllBackendsFailedException] should be thrownBy subject.get(url)   // a 500 falls through; both failed: warned
    asked.get shouldBe 1
    status = 404
    (the[HttpStatusException] thrownBy subject.get(url)).code shouldBe 404
    thePoint {
      asked.get shouldBe 1
    }
  }

  "a chain whose last leg says not found" should "rethrow that answer" in {
    val url    = uniqueUrl("absent")
    var status = 500
    val subject = chain("first" -> failing("no fixture"), "live" -> new ScriptedByUrlHttpFetch(u => throw new HttpStatusException(status, "GET", u, None)))
    an[AllBackendsFailedException] should be thrownBy subject.get(url)
    status = 404
    thePoint {
      (the[HttpStatusException] thrownBy subject.get(url)).code shouldBe 404
    }
  }

  "a chain whose leg finds a host's breaker open" should "keep failing while open and answer once the host does" in {
    val host    = s"details-${UUID.randomUUID()}.test"
    var open    = true
    val direct  = new ScriptedByUrlHttpFetch(_ => if open then throw new CircuitOpenException(host, 5000L) else "answer")
    val subject = chain("proxy" -> failing("proxy down"), "direct" -> direct)
    an[AllBackendsFailedException] should be thrownBy subject.get(s"https://$host/a")
    an[AllBackendsFailedException] should be thrownBy subject.get(s"https://$host/b")
    open = false
    thePoint {
      subject.get(s"https://$host/c") shouldBe "answer"
    }
  }

  "a chain's outcome callback" should "never break the fetch it observes" in {
    val leg     = s"meter-${UUID.randomUUID()}"
    val subject = new FallbackHttpFetch(Seq(leg -> new ConstantHttpFetch("answer")), SpecStopwatch.Frozen,
      onOutcome = (_, _) => throw new IllegalStateException("meter down"))
    subject.get(uniqueUrl("metered")) shouldBe "answer"
  }

  "AllBackendsFailedException.hostDown" should "give the soonest breaker when every leg is open or recoverable" in {
    def composite(failures: Throwable*) = new AllBackendsFailedException("all failed", failures.map(_ => "leg").toList, failures)
    val timedOut = new java.net.http.HttpTimeoutException("slow")
    AllBackendsFailedException.hostDown(composite(new CircuitOpenException("a", 900L), new CircuitOpenException("a", 300L))).map(_.openForMs) shouldBe Some(300L)
    AllBackendsFailedException.hostDown(composite(timedOut, new CircuitOpenException("a", 300L))).map(_.openForMs) shouldBe Some(300L)
    AllBackendsFailedException.hostDown(composite(new HttpStatusException(404, "GET", "https://a.test/", None), new CircuitOpenException("a", 300L))) shouldBe None
    AllBackendsFailedException.hostDown(composite(timedOut)) shouldBe None
    AllBackendsFailedException.hostDown(new RuntimeException("wraps", composite(new CircuitOpenException("a", 300L)))).map(_.openForMs) shouldBe Some(300L)
    AllBackendsFailedException.hostDown(new RuntimeException("no composite")) shouldBe None
  }

  "AllBackendsFailedException.legFailed" should "find a leg in an error, its causes and what they carry suppressed, and nowhere else" in {
    val composite = new AllBackendsFailedException("all failed", List("proxy", "direct"))
    AllBackendsFailedException.legFailed(composite, "proxy") shouldBe true
    AllBackendsFailedException.legFailed(composite, "zyte") shouldBe false
    AllBackendsFailedException.legFailed(new RuntimeException("wraps", composite), "direct") shouldBe true
    val carrier = new RuntimeException("retried")
    carrier.addSuppressed(new IOException("first try"))
    carrier.addSuppressed(composite)
    AllBackendsFailedException.legFailed(carrier, "proxy") shouldBe true
    AllBackendsFailedException.legFailed(new RuntimeException("plain", new IOException("cause")), "proxy") shouldBe false
    AllBackendsFailedException.legFailed(null, "proxy") shouldBe false
    val first, second = new RuntimeException("loop")
    first.initCause(second); second.initCause(first)
    AllBackendsFailedException.legFailed(first, "proxy") shouldBe false
  }
}
