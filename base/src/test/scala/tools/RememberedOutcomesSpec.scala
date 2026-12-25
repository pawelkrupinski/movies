package tools

import java.io.IOException
import java.util.concurrent.atomic.AtomicInteger

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** One outcome per key: the first ask's value or failure is every later ask's; an ask cut short is forgotten. */
class RememberedOutcomesSpec extends AnyFlatSpec with Matchers {
  "RememberedOutcomes" should "give every later ask of a key the first ask's value, asking once" in {
    val outcomes = new RememberedOutcomes[String, Int]
    val asks     = new AtomicInteger
    outcomes.once("a")(asks.incrementAndGet()) shouldBe 1
    outcomes.once("a")(asks.incrementAndGet()) shouldBe 1
    asks.get shouldBe 1
  }

  it should "replay the first ask's failure to every later ask, asking once" in {
    val outcomes = new RememberedOutcomes[String, Int]
    val asks     = new AtomicInteger
    def failing: Int = { asks.incrementAndGet(); throw new IOException("gone") }
    the[IOException] thrownBy outcomes.once("a")(failing) should have message "gone"
    the[IOException] thrownBy outcomes.once("a")(failing) should have message "gone"
    asks.get shouldBe 1
  }

  it should "forget a key whose ask was cut short, so the next ask makes its own" in {
    val outcomes = new RememberedOutcomes[String, Int]
    an[InterruptedException] should be thrownBy outcomes.once("a")(throw new InterruptedException("probe stopped"))
    outcomes.once("a")(7) shouldBe 7
  }
}
