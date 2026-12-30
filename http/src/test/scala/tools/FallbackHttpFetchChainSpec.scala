package tools

import java.io.IOException

import clients.tools.FailingHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a chain says about a failing ask, word for word: the verb and URL its composite names. */
class FallbackHttpFetchChainSpec extends AnyFlatSpec with Matchers {

  private def uniqueUrl(): String = s"https://chain.test/${java.util.UUID.randomUUID()}"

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
}
