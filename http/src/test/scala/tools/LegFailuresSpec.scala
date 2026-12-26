package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LegFailuresSpec extends AnyFlatSpec with Matchers {

  private def status(code: Int) = new HttpStatusException(code, "GET", "https://a.test/", None)

  "SameOnEveryRoute" should "end the chain on the origin's not-found and on its 401, not on a 403 or a lost connection" in {
    LegFailures.SameOnEveryRoute(status(404)) shouldBe true
    LegFailures.SameOnEveryRoute(status(401)) shouldBe true
    LegFailures.SameOnEveryRoute(status(403)) shouldBe false
    LegFailures.SameOnEveryRoute(status(500)) shouldBe false
    LegFailures.SameOnEveryRoute(new java.io.IOException("reset")) shouldBe false
  }

  "OriginAnswered" should "end the chain on a not-found alone" in {
    LegFailures.OriginAnswered(status(404)) shouldBe true
    LegFailures.OriginAnswered(status(401)) shouldBe false
  }

  "hostWide" should "hold when any leg found its host's breaker open" in {
    val timedOut = new java.net.http.HttpTimeoutException("slow")
    LegFailures.hostWide(Seq(timedOut, new CircuitOpenException("a.test", 5L))) shouldBe true
    LegFailures.hostWide(Seq(new CircuitOpenException("a.test", 5L))) shouldBe true
    LegFailures.hostWide(Seq(timedOut, status(500))) shouldBe false
    LegFailures.hostWide(Nil) shouldBe false
  }
}
