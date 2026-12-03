package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.{ExecutionException, TimeoutException}

class FetchClockSettledSpec extends AnyFlatSpec with Matchers {
  "FetchClock.settled" should "answer a result, `None` on a timeout, and the fetch's own failure unwrapped" in {
    FetchClock.settled(5) shouldBe Some(5)
    FetchClock.settled[Int](throw new TimeoutException("late")) shouldBe None
    val boom = new IllegalStateException("boom")
    the[IllegalStateException] thrownBy FetchClock.settled[Int](throw new ExecutionException(boom)) shouldBe theSameInstanceAs(boom)
  }
}
