package services.movies

import models.Cinema
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.DurationInt

/** The pure decisions of the change-apply side, over plain values: no stream, no clock, no fakes. */
class MovieChangeApplyDecisionsSpec extends AnyFlatSpec with Matchers {

  private val debounce = MovieChangeStream.Debounce(quiet = 30.seconds, cap = 2.minutes)
  private val cinemas  = Cinema.all.take(2).toSeq

  "Debounce.dueFor" should "be `quiet` after the event while that is within the cap" in {
    debounce.dueFor(openedAt = 1_000L, now = 5_000L) shouldBe 35_000L
  }

  it should "never pass `cap` after the burst's first event" in {
    debounce.dueFor(openedAt = 1_000L, now = 100_000L) shouldBe 121_000L
  }

  "venuesAfter" should "add each riding event's venue to the set seen so far" in {
    val Seq(a, b) = cinemas
    MovieChangeApply.venuesAfter(Some(Set(a)), Some(b)) shouldBe Some(Set(a, b))
  }

  it should "give up on venues for good once an event rode that was not at a known venue" in {
    MovieChangeApply.venuesAfter(Some(Set(cinemas.head)), None) shouldBe None
    MovieChangeApply.venuesAfter(None, Some(cinemas.head)) shouldBe None
  }

  "opensNow" should "open only a cursor that is not running and not waiting on a deferred open" in {
    MovieChangeStream.opensNow(watching = false, openDeferred = false) shouldBe true
    MovieChangeStream.opensNow(watching = true, openDeferred = false) shouldBe false
    MovieChangeStream.opensNow(watching = false, openDeferred = true) shouldBe false
  }
}
