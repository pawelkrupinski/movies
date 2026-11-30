package services.alerts

import java.time.Instant

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import BurstLimit.Window

/** The burst limit's decision over a window's counts, with no notifier or clock. */
class BurstLimitSpec extends AnyFlatSpec with Matchers {
  private val burst = AlertBurst(max = 2, window = 10.minutes)
  private val t0    = Instant.parse("2026-12-01T10:00:00Z")

  "A page" should "go through while the window has room, opening the first window at its arrival" in {
    BurstLimit.admit(Window.Fresh, t0, "m", burst, "venue") shouldBe (Window(t0, 1, 0), List("m"))
  }

  "The first page past the limit" should "be held back with a notice, and later ones silently" in {
    val full = Window(t0, 2, 0)
    val (afterFirst, firstOut) = BurstLimit.admit(full, t0.plusSeconds(1), "m", burst, "venue")
    afterFirst shouldBe Window(t0, 2, 1)
    firstOut.size shouldBe 1
    firstOut.head should include("More than 2 venue pages")
    BurstLimit.admit(afterFirst, t0.plusSeconds(2), "m", burst, "venue") shouldBe (Window(t0, 2, 2), Nil)
  }

  "A window that ran out" should "report what it held and start over with the page" in {
    val (next, out) = BurstLimit.admit(Window(t0, 2, 3), t0.plusSeconds(600), "m", burst, "venue")
    next shouldBe Window(t0.plusSeconds(600), 1, 0)
    out.size shouldBe 2
    out.head should include("3 venue page(s) were held back")
    out.last shouldBe "m"
  }
}
