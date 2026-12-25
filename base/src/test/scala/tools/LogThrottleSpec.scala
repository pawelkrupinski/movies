package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LogThrottleSpec extends AnyFlatSpec with Matchers {

  "A log throttle" should "admit the first call, hold back the rest of the interval, then admit again with the count held back" in {
    var now      = 0L
    val throttle = new LogThrottle(intervalNanos = 100, new Stopwatch(() => now))
    throttle.admit() shouldBe Some(0)
    now = 50
    throttle.admit() shouldBe None
    throttle.admit() shouldBe None
    now = 100
    throttle.admit() shouldBe Some(2)
    throttle.admit() shouldBe None
  }

  it should "admit a call that comes well after the interval, not only one that lands on it" in {
    var now      = 0L
    val throttle = new LogThrottle(intervalNanos = 100, new Stopwatch(() => now))
    throttle.admit() shouldBe Some(0)
    now = 250
    throttle.admit() shouldBe Some(0)
  }

  it should "keep its allowance to itself" in {
    val first  = new LogThrottle(intervalNanos = Long.MaxValue, new _root_.tools.Stopwatch(() => 0L))
    val second = new LogThrottle(intervalNanos = Long.MaxValue, new _root_.tools.Stopwatch(() => 0L))
    first.admit() shouldBe Some(0)
    second.admit() shouldBe Some(0)
  }
}
