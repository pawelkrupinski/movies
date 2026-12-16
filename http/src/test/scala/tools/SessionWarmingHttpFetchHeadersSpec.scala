package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import clients.tools.HeaderRecordingFetch

/** The warming wrapper is the other delegating fetch on the residential-proxy path,
 *  and it carried the same silent header loss as [[FallbackHttpFetch]] — see
 *  [[FallbackHttpFetchHeadersSpec]] for the outage that surfaced the class of bug. */
class SessionWarmingHttpFetchHeadersSpec extends AnyFlatSpec with Matchers {

  private val Bearer = Map("Authorization" -> "Bearer jwt-token")

  "SessionWarmingHttpFetch" should "carry request headers through to the delegate" in {
    val delegate = new HeaderRecordingFetch("body")
    new SessionWarmingHttpFetch(delegate, "https://www.multikino.pl/")
      .get("https://www.multikino.pl/api/x", Bearer) shouldBe "body"
    delegate.seen shouldBe Seq("https://www.multikino.pl/api/x" -> Bearer)
  }
}
