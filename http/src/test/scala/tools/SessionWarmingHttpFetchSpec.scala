package tools

import clients.tools.QueuedAnswersHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SessionWarmingHttpFetchSpec extends AnyFlatSpec with Matchers {

  private val Home = "https://www.multikino.pl/"
  private val Api  = "https://www.multikino.pl/api/x"

  "SessionWarmingHttpFetch" should "pass through when the first GET succeeds — no warm-up" in {
    val f = new QueuedAnswersHttpFetch(Api -> Seq(Right("ok")))
    new SessionWarmingHttpFetch(f, Home).get(Api) shouldBe "ok"
    f.calls shouldBe List(Api)
  }

  it should "warm the homepage then retry when the first GET fails (the Multikino 401 case)" in {
    val f = new QueuedAnswersHttpFetch(
      Api  -> Seq(Left(new RuntimeException("HTTP 401")), Right("warmed-ok")),
      Home -> Seq(Right("<html/>")))
    new SessionWarmingHttpFetch(f, Home).get(Api) shouldBe "warmed-ok"
    f.calls shouldBe List(Api, Home, Api)
  }

  it should "still retry the target even if the warm-up GET itself fails" in {
    val f = new QueuedAnswersHttpFetch(
      Api  -> Seq(Left(new RuntimeException("HTTP 401")), Right("ok-anyway")),
      Home -> Seq(Left(new RuntimeException("home boom"))))
    new SessionWarmingHttpFetch(f, Home).get(Api) shouldBe "ok-anyway"
    f.calls shouldBe List(Api, Home, Api)
  }

  it should "propagate the failure when the retry also fails (→ FallbackHttpFetch rolls to direct)" in {
    val f = new QueuedAnswersHttpFetch(
      Api  -> Seq(Left(new RuntimeException("401 #1")), Left(new RuntimeException("401 #2"))),
      Home -> Seq(Right("<html/>")))
    val e = the[RuntimeException] thrownBy new SessionWarmingHttpFetch(f, Home).get(Api)
    e.getMessage shouldBe "401 #2"
    f.calls shouldBe List(Api, Home, Api)
  }
}
