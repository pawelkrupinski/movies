package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.EventBursts
import services.identity.vocabulary.EventBursts.Burst
import services.movies.MovieChangeStream

import scala.concurrent.duration._
import tools.ThePoint.thePoint

/** [[EventBursts]]: when an [[services.identity.vocabulary.EventTrigger]]'s run is due, from its requests' times alone. */
class EventBurstsSpec extends AnyFlatSpec with Matchers {
  private val window = MovieChangeStream.Debounce(30.seconds, 2.minutes)

  "A request opening a burst" should "be due a quiet period after it" in {
    thePoint {
      EventBursts.requested(None, window, 1000L) shouldBe Burst(1000L, 31000L)
    }
  }

  "A request in a burst" should "push it a quiet period past itself, keeping its first request" in {
    thePoint {
      EventBursts.requested(Some(Burst(1000L, 31000L)), window, 21000L) shouldBe Burst(1000L, 51000L)
    }
  }

  it should "never push it past the cap after its first request, however long the burst" in {
    thePoint {
      EventBursts.requested(Some(Burst(0L, 30000L)), window, 100000L) shouldBe Burst(0L, 120000L)    // quiet would be 130 s
      EventBursts.requested(Some(Burst(0L, 30000L)), window, 90000L) shouldBe Burst(0L, 120000L)     // exactly at the cap
      EventBursts.requested(Some(Burst(0L, 30000L)), window, 89999L) shouldBe Burst(0L, 119999L)     // a milli under it
    }
  }

  "The run" should "be due when the soonest burst is, never in the past" in {
    thePoint {
      EventBursts.dueIn(Seq(Burst(0L, 50000L), Burst(10000L, 15000L)), 10000L) shouldBe Some(5000L)
      EventBursts.dueIn(Seq(Burst(0L, 15000L)), 15000L) shouldBe Some(0L)
      EventBursts.dueIn(Seq(Burst(0L, 15000L)), 20000L) shouldBe Some(0L)
    }
  }

  it should "not be due at all with no burst" in {
    thePoint {
      EventBursts.dueIn(Nil, 10000L) shouldBe None
    }
  }

  "A retry" should "run after the backoff and double it up to its most" in {
    thePoint {
      EventBursts.retried(1.minute, 15.minutes, None) shouldBe ((Some(60000L), 2.minutes))
      EventBursts.retried(10.minutes, 15.minutes, None) shouldBe ((Some(600000L), 15.minutes))
      EventBursts.retried(15.minutes, 15.minutes, None) shouldBe ((Some(900000L), 15.minutes))
    }
  }

  it should "leave a run due sooner (or as soon) in place, yet still double" in {
    thePoint {
      EventBursts.retried(1.minute, 15.minutes, Some(60000L)) shouldBe ((None, 2.minutes))
      EventBursts.retried(1.minute, 15.minutes, Some(5000L)) shouldBe ((None, 2.minutes))
      EventBursts.retried(1.minute, 15.minutes, Some(60001L)) shouldBe ((Some(60000L), 2.minutes))
    }
  }
}
