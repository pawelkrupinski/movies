package tools

import java.io.IOException
import java.util.UUID
import java.util.concurrent.atomic.AtomicInteger

import clients.tools.{ConstantHttpFetch, FailingHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** What a fallback chain keys, says and throws, verb by verb: the lines it writes for each way of asking it. */
class FallbackHttpFetchDetailsSpec extends AnyFlatSpec with Matchers {

  private val log = ClassLog.of(classOf[FallbackHttpFetch])

  private def uniqueUrl(label: String): String = s"https://details-spec.test/$label-${UUID.randomUUID()}"

  private def failing(message: String): HttpFetch = new FailingHttpFetch((_, _) => new IOException(message))

  private def chain(legs: (String, HttpFetch)*): FallbackHttpFetch = new FallbackHttpFetch(legs, SpecStopwatch.Frozen)

  "a chain" should "refuse to be built over no backend" in {
    the[IllegalArgumentException] thrownBy new FallbackHttpFetch(Nil, SpecStopwatch.Frozen) should have message
      "requirement failed: FallbackHttpFetch needs at least one backend"
  }

  it should "name the verb it was asked with in its warning, each way of asking" in {
    val asks: Seq[(String, String, (HttpFetch, String) => Any)] = Seq(
      ("get", "get", (c, u) => c.get(u)),
      ("get", "get-headers", (c, u) => c.get(u, Map("a" -> "b"))),
      ("get", "get-reply", (c, u) => c.getReply(u, Map.empty)),
      ("getBytes", "bytes", (c, u) => c.getBytes(u)),
      ("post", "post", (c, u) => c.post(u, "body", "text/plain")),
      ("post", "post-headers", (c, u) => c.post(u, "body", "text/plain", Map("a" -> "b"))),
      ("post", "post-reply", (c, u) => c.postReply(u, "body", "text/plain")))
    val asked = asks.map { (verb, label, ask) =>
      val url = uniqueUrl(label)
      an[AllBackendsFailedException] should be thrownBy ask(chain("first" -> failing("one down"), "second" -> failing("two down")), url)
      (verb, url)
    }
    thePoint {
      asked.foreach { (verb, url) =>
        log.about(url).filter(_._1 == "warn").map(_._2) shouldBe List(
          s"FallbackHttpFetch All 2 backends failed for $verb $url:\n  first: IOException: one down\n  second: IOException: two down")
      }
    }
  }

  it should "say 'null' for a failure with no message, and leave a leg's debug line naming its fall-through" in {
    val url = uniqueUrl("null-message")
    an[AllBackendsFailedException] should be thrownBy chain("first" -> new FailingHttpFetch((_, _) => new IOException()),
      "second" -> failing("two down")).get(url)
    log.about(url).filter(_._1 == "debug").map(_._2) should contain(s"FallbackHttpFetch get $url — first: IOException: null; trying next backend")
  }

  "a chain whose legs end it on the origin's answer" should "rethrow that answer without asking the later legs, logging it once" in {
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
    asked.get shouldBe 1
    thePoint {
      log.about(url).filter(_._2.contains("origin answered")) shouldBe List(
        "debug" -> s"FallbackHttpFetch get $url — proxy: HttpStatusException: HTTP 404 for GET $url; the origin answered, not trying later backends",
        "info"  -> s"get $url — the origin answered (HTTP 404 for GET $url) after its logged failure (0 unlogged repeat(s))")
    }
  }

  "a chain whose last leg says not found" should "rethrow that answer, closing the failure it had logged" in {
    val url    = uniqueUrl("absent")
    var status = 500
    val subject = chain("first" -> failing("no fixture"), "live" -> new ScriptedByUrlHttpFetch(u => throw new HttpStatusException(status, "GET", u, None)))
    an[AllBackendsFailedException] should be thrownBy subject.get(url)
    status = 404
    (the[HttpStatusException] thrownBy subject.get(url)).code shouldBe 404
    log.about(url).filter(l => l._1 == "debug" && l._2.contains("NOT FOUND")) shouldBe List(
      "debug" -> s"FallbackHttpFetch get $url — every backend failed and the last says NOT FOUND; propagating that rather than a composite failure")
    log.about(url).filter(_._1 == "info") shouldBe List(
      "info" -> s"get $url — answered not found (HTTP 404 for GET $url) after its logged failure (0 unlogged repeat(s))")
  }

  "a chain whose leg finds a host's breaker open" should "warn once per host, hold its repeats back and close the host's incident on an answer" in {
    val host    = s"details-${UUID.randomUUID()}.test"
    var open    = true
    val direct  = new ScriptedByUrlHttpFetch(_ => if (open) throw new CircuitOpenException(host, 5000L) else "answer")
    val subject = chain("proxy" -> failing("proxy down"), "direct" -> direct)
    an[AllBackendsFailedException] should be thrownBy subject.get(s"https://$host/a")
    an[AllBackendsFailedException] should be thrownBy subject.get(s"https://$host/b")
    open = false
    subject.get(s"https://$host/c") shouldBe "answer"
    log.about(host).filter(_._2.startsWith("get host")) shouldBe List(
      "debug" -> s"get host $host — same failure as already logged; not repeating it at WARN",
      "info"  -> s"get host $host — answered after its logged failure (1 unlogged repeat(s))")
  }

  it should "key a host-less URL's incident under a question mark" in {
    val marker  = s"hostless-${UUID.randomUUID()}"
    val subject = chain("only" -> new FailingHttpFetch((_, _) => new CircuitOpenException("somewhere.test", 5000L)))
    an[AllBackendsFailedException] should be thrownBy subject.get(marker)
    an[AllBackendsFailedException] should be thrownBy subject.get(marker)
    log.about("get host ? ").map(_._2) should contain("get host ? — same failure as already logged; not repeating it at WARN")
  }

  "a chain's outcome callback" should "never break the fetch it observes, and its failure is warned" in {
    val leg     = s"meter-${UUID.randomUUID()}"
    val subject = new FallbackHttpFetch(Seq(leg -> new ConstantHttpFetch("answer")), SpecStopwatch.Frozen,
      onOutcome = (_, _) => throw new IllegalStateException("meter down"))
    subject.get(uniqueUrl("metered")) shouldBe "answer"
    log.about(leg).map(_._2) shouldBe List(s"the outcome callback for leg $leg failed: meter down")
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
