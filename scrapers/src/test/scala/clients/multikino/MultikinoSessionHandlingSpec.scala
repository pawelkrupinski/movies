package clients.multikino

import clients.tools.QueuedAnswersHttpFetch
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.MultikinoClient

import services.movies.SingleCountryNormalizer.titleNormalizer

/** Exercises `MultikinoClient`'s built-in session handling — optimistic API
 *  call, homepage warm-up on failure, then retry — by driving `fetch()`
 *  against an in-memory `HttpFetch`. The same code path runs in
 *  production (`RealHttpFetch`) and in fixture tests (`FakeHttpFetch`),
 *  because the rules live inside the client rather than in a wrapper
 *  callers compose around the fetch. */
class MultikinoSessionHandlingSpec extends AnyFlatSpec with Matchers {

  private val HomeUrl  = "https://www.multikino.pl/"
  private val EmptyApi = """{"result":[]}"""

  "MultikinoClient.fetch" should "hit only the API URL when the first call succeeds" in {
    val http = new QueuedAnswersHttpFetch(MultikinoClient.ApiUrl -> Seq(Right(EmptyApi)))

    new MultikinoClient(http, titles = titleNormalizer).fetch() shouldBe empty
    http.calls shouldBe List(MultikinoClient.ApiUrl)
  }

  it should "warm up the homepage then retry the API when the first API call fails" in {
    val http = new QueuedAnswersHttpFetch(
      MultikinoClient.ApiUrl -> Seq(Left(new RuntimeException("HTTP 401")), Right(EmptyApi)),
      HomeUrl                -> Seq(Right("<html/>")),
    )

    new MultikinoClient(http, titles = titleNormalizer).fetch() shouldBe empty
    http.calls shouldBe List(MultikinoClient.ApiUrl, HomeUrl, MultikinoClient.ApiUrl)
  }

  it should "propagate the failure when the retry also fails" in {
    val http = new QueuedAnswersHttpFetch(
      MultikinoClient.ApiUrl -> Seq(
        Left(new RuntimeException("HTTP 401 #1")),
        Left(new RuntimeException("HTTP 401 #2")),
      ),
      HomeUrl                -> Seq(Right("<html/>")),
    )

    val thrown = the[RuntimeException] thrownBy new MultikinoClient(http, titles = titleNormalizer).fetch()
    thrown.getMessage should include ("HTTP 401 #2")
    http.calls shouldBe List(MultikinoClient.ApiUrl, HomeUrl, MultikinoClient.ApiUrl)
  }
}
