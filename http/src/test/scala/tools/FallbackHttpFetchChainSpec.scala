package tools

import java.io.IOException

import clients.tools.{FailingHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** What a chain says about a failing ask, word for word: the verb and URL its composite names, and the lines that tell
 *  an operator an incident began, went on without repeating, or ended -- keyed by the URL, or by the HOST while a leg's
 *  breaker is open. */
class FallbackHttpFetchChainSpec extends AnyFlatSpec with Matchers {

  private def uniqueUrl(host: String = "chain.test"): String = s"https://$host/${java.util.UUID.randomUUID()}"

  /** What the chain says about `marker`, apart from each leg's own "trying next backend" detail. */
  private object log {
    def addedBy(marker: String)(body: => Unit): List[(String, String)] =
      ClassLog.of(classOf[FallbackHttpFetch]).addedBy(marker)(body).filterNot(_._2.endsWith("trying next backend"))
  }

  private def failingWith(error: => Throwable): HttpFetch = new FailingHttpFetch((_, _) => error)

  private def twoFailing(): FallbackHttpFetch =
    new FallbackHttpFetch(Seq("a" -> failingWith(new IOException("x")), "b" -> failingWith(new IOException())), _root_.tools.SpecStopwatch.Frozen)

  "a chain whose every leg failed" should "name the verb, the URL and each leg's failure, whichever call asked" in {
    val chain = twoFailing()
    def detail(verb: String, url: String) = s"All 2 backends failed for $verb $url:\n  a: IOException: x\n  b: IOException: null"
    val url   = uniqueUrl()
    val asks: List[(String, String => Any)] = List(
      "get"      -> (u => chain.get(u)),
      "get"      -> (u => chain.get(u, Map("h" -> "v"))),
      "get"      -> (u => chain.getReply(u, Map.empty)),
      "post"     -> (u => chain.postReply(u, "b", "text/plain")),
      "getBytes" -> (u => chain.getBytes(u)),
      "post"     -> (u => chain.post(u, "b", "text/plain")),
      "post"     -> (u => chain.post(u, "b", "text/plain", Map("h" -> "v"))))
    asks.foreach { (verb, ask) =>
      val thrown = the[AllBackendsFailedException] thrownBy ask(url)
      thrown.getMessage shouldBe detail(verb, url)
      thrown.failedLegs shouldBe List("a", "b")
    }
  }

  it should "warn once with the whole detail, then say the repeat was held back" in {
    val chain = twoFailing()
    val url   = uniqueUrl()
    val first = log.addedBy(url)(a[AllBackendsFailedException] should be thrownBy chain.get(url))
    first shouldBe List("warn" -> s"FallbackHttpFetch All 2 backends failed for get $url:\n  a: IOException: x\n  b: IOException: null")
    thePoint {
      log.addedBy(url)(a[AllBackendsFailedException] should be thrownBy chain.get(url)) shouldBe
        List("debug" -> s"get $url — same failure as already logged; not repeating it at WARN")
    }
  }

  "a URL that fails and then answers" should "say once that it recovered, naming the repeats held back" in {
    var up    = false
    val chain = new FallbackHttpFetch(Seq("a" -> new ScriptedByUrlHttpFetch(_ => if up then "ok" else throw new IOException("x"))), _root_.tools.SpecStopwatch.Frozen)
    val url   = uniqueUrl()
    a[AllBackendsFailedException] should be thrownBy chain.get(url)
    a[AllBackendsFailedException] should be thrownBy chain.get(url)
    up = true
    log.addedBy(url)(chain.get(url) shouldBe "ok") shouldBe List("info" -> s"get $url — answered after its logged failure (1 unlogged repeat(s))")
    log.addedBy(url)(chain.get(url) shouldBe "ok") shouldBe Nil
  }

  "a chain with a leg whose breaker is open" should "keep one incident for the host whatever the URL and countdown, and say when the host answers" in {
    val host  = s"chain-open-${java.util.UUID.randomUUID()}.test"
    var open  = true
    var left  = 60000L
    val leg   = new ScriptedByUrlHttpFetch(_ => if open then { left -= 7; throw new CircuitOpenException(host, left) } else "ok")
    val chain = new FallbackHttpFetch(Seq("proxy" -> failingWith(new IOException("x")), "direct" -> leg), _root_.tools.SpecStopwatch.Frozen)
    val one   = s"https://$host/one"
    val two   = s"https://$host/two"
    log.addedBy(host)(a[AllBackendsFailedException] should be thrownBy chain.get(one)).map(_._1) shouldBe List("warn")
    log.addedBy(host)(a[AllBackendsFailedException] should be thrownBy chain.get(two)) shouldBe
      List("debug" -> s"get host $host — same failure as already logged; not repeating it at WARN")
    open = false
    thePoint {
      log.addedBy(host)(chain.get(s"https://$host/three") shouldBe "ok") shouldBe
        List("info" -> s"get host $host — answered after its logged failure (1 unlogged repeat(s))")
    }
  }

  "a leg that is the origin answering" should "end the chain, and say so once the URL's earlier failure is over" in {
    val url   = uniqueUrl()
    var origin = false
    val both  = new FallbackHttpFetch(Seq("a" -> new ScriptedByUrlHttpFetch(u => if origin then throw new HttpStatusException(404, "GET", u, None) else throw new IOException("x"))),
      _root_.tools.SpecStopwatch.Frozen, endsChain = FallbackHttpFetch.OriginAnswered)
    a[AllBackendsFailedException] should be thrownBy both.get(url)
    origin = true
    log.addedBy(url)(a[HttpStatusException] should be thrownBy both.get(url)).filter(_._1 == "info") shouldBe
      List("info" -> s"get $url — the origin answered (HTTP 404 for GET $url) after its logged failure (0 unlogged repeat(s))")
  }

  "a last leg answering not found" should "propagate it and say so once the URL's earlier failure is over" in {
    var origin = false
    val chain = new FallbackHttpFetch(Seq("a" -> failingWith(new IOException("x")),
      "b" -> new ScriptedByUrlHttpFetch(u => if origin then throw new HttpStatusException(404, "GET", u, None) else throw new IOException("y"))),
      _root_.tools.SpecStopwatch.Frozen)
    val url   = uniqueUrl()
    a[AllBackendsFailedException] should be thrownBy chain.get(url)
    origin = true
    log.addedBy(url)(a[HttpStatusException] should be thrownBy chain.get(url)).filter(_._1 == "info") shouldBe
      List("info" -> s"get $url — answered not found (HTTP 404 for GET $url) after its logged failure (0 unlogged repeat(s))")
  }

  "a host-wide failure of a URL that names no host" should "be one incident under a placeholder host" in {
    val url   = s"no-host-${java.util.UUID.randomUUID()}"
    val chain = new FallbackHttpFetch(Seq("a" -> failingWith(new CircuitOpenException("h", 1000L))), _root_.tools.SpecStopwatch.Frozen)
    a[AllBackendsFailedException] should be thrownBy chain.get(url)
    log.addedBy("get host ?")(a[AllBackendsFailedException] should be thrownBy chain.get(url)).map(_._2) shouldBe
      List("get host ? — same failure as already logged; not repeating it at WARN")
  }
}
