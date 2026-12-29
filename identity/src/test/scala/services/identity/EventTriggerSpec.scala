package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.MovieChangeStream
import tools.{ManualScheduler, MutableClock}

import java.time.{Duration, Instant}
import scala.concurrent.duration.*
import services.identity.vocabulary.EventTrigger
import ratchets.testsupport.ThePoint.thePoint

/** [[EventTrigger]] runs a projection once a burst of the model's batches goes quiet, and never later than the cap
 *  after the burst's first — so a scrape's change reaches the films within the cap, a burst in one projection. */
class EventTriggerSpec extends AnyFlatSpec with Matchers {

  private final class World {
    val clock     = new MutableClock(Instant.parse("2026-10-04T18:00:00Z"))
    val scheduler = new ManualScheduler(clock)
    var runs      = 0
    var settles   = true
    val trigger   = new EventTrigger(() => { runs += 1; settles }, MovieChangeStream.Debounce(30.seconds, 2.minutes), scheduler, clock)
    def after(seconds: Long): Unit = scheduler.advance(Duration.ofSeconds(seconds))
    def afterMillis(millis: Long): Unit = scheduler.advance(Duration.ofMillis(millis))
  }

  "a projection trigger" should "run once a burst goes quiet, the burst in one run" in {
    val w = new World
    w.trigger.request(); w.after(10); w.trigger.request(); w.after(10); w.trigger.request()
    w.after(29)
    w.runs shouldBe 0                       // each request pushed it 30 s on
    w.after(1)
    w.runs shouldBe 1
    w.after(600)
    thePoint {
      w.runs shouldBe 1                       // nothing asked since
    }
  }

  it should "run at the cap after a burst's first request however long the burst" in {
    val w = new World
    (1 to 12).foreach { _ => w.trigger.request(); w.after(20) }   // never 30 s quiet, 240 s long
    w.runs shouldBe 2                       // at 120 s, and 120 s after the next burst's first, at 240 s
  }

  it should "run an answer's short window within it, however a scrape's long one keeps asking beside it" in {
    val w = new World
    w.trigger.request(); w.after(10)
    w.trigger.request(EventTrigger.Answer); w.trigger.request()   // a scrape asking again must not push the answer back
    w.after(1)
    w.runs shouldBe 1
    (1 to 10).foreach { _ => w.trigger.request(EventTrigger.Answer); w.afterMillis(500) }   // a burst of answers, never a second quiet
    w.runs shouldBe 2                       // at the 5 s cap after the burst's first
    w.after(60)
    thePoint {
      w.runs shouldBe 2                       // nothing asked since
    }
  }

  // Read once (CLAUDE.md): a caller that read the clock for its unit of work asks at that instant, and the burst is the same.
  it should "run as a request does when asked at its caller's instant" in {
    val w = new World
    w.trigger.requestAt(w.clock.millis())
    w.after(29)
    w.runs shouldBe 0
    w.after(2)
    thePoint {
      w.runs shouldBe 1
    }
  }

  it should "not run until asked" in {
    val w = new World
    w.after(3600)
    w.runs shouldBe 0
  }

  it should "run again after a doubling backoff while a run does not settle, and from the start once one does" in {
    // There is no period to come back on: a refused or failed projection, or one whose film still lacks its TMDB details,
    // is tried again by the trigger itself.
    val w = new World
    w.settles = false
    w.trigger.request(); w.after(30)
    w.runs shouldBe 1
    w.after(59); w.runs shouldBe 1
    w.after(1);  w.runs shouldBe 2           // 1 min
    w.after(120); w.runs shouldBe 3          // 2 min
    w.settles = true
    w.after(240); w.runs shouldBe 4          // 4 min, and settled: no more
    w.after(3600); w.runs shouldBe 4
    w.settles = false
    thePoint {
      w.trigger.request(); w.after(30); w.runs shouldBe 5
      w.after(60); w.runs shouldBe 6           // the backoff started over
    }
  }

  it should "leave a run already due sooner when asked to retry one made elsewhere" in {
    val w = new World
    w.trigger.request()                      // due in 30 s
    w.trigger.retry()                        // 1 min: later, so the run due stands
    w.after(30); w.runs shouldBe 1
    w.after(3600); w.runs shouldBe 1
    w.trigger.retry()                        // the hourly reconcile did not settle: 1 min (the settled run reset it)
    thePoint {
      w.after(59); w.runs shouldBe 1
      w.after(1); w.runs shouldBe 2
    }
  }

  // A request on the model's thread landing between a retry's read of the pending run and its own scheduling: the
  // retry, still seeing only the long run it read, scheduled its backoff as the later change and so cancelled the
  // request's sooner run -- the burst waited out the backoff (1 to 15 min) instead of its debounce.
  it should "keep a burst's sooner run when a request lands while a retry is deciding" in {
    val w = new World
    w.trigger.request(MovieChangeStream.Debounce(10.minutes, 20.minutes))   // a run due in 10 min is pending
    w.scheduler.beforeNextDelayRead(w.trigger.request())                    // due in 30 s, asked mid-retry
    w.trigger.retry()                                                       // backoff 1 min
    thePoint {
      w.after(30); w.runs shouldBe 1
    }
  }

  // KINOWO-31: a drain on a stopping worker asked its trigger for a run after the trigger's scheduler had shut
  // down; the RejectedExecutionException reached the model's `safely`, which logged an error and rebuilt the
  // whole model from its store on the way out.
  it should "ask nothing of a scheduler that has shut down, its worker stopping" in {
    val w = new World
    w.trigger.request()
    w.scheduler.shutdown()
    noException should be thrownBy { w.trigger.request(); w.trigger.retry(); w.trigger.once(1.second)(()) }
    w.runs shouldBe 0
  }

  // A run that threw went into its future, and nothing ran it again until the next request (the concurrency review's P3).
  it should "run again after the backoff when a run throws" in {
    val w = new World
    var failing = true
    val trigger = new EventTrigger(() => { w.runs += 1; if failing then throw new IllegalStateException("projection failed"); true },
      MovieChangeStream.Debounce(30.seconds, 2.minutes), w.scheduler, w.clock)
    trigger.request()
    scala.util.Try(w.after(30))
    w.runs shouldBe 1
    failing = false
    w.after(60)
    thePoint {
      w.runs shouldBe 2
    }
  }

  "a one-off run" should "wait the time it is given, and run once" in {
    val w = new World
    var ran = 0
    w.trigger.once(10.seconds)(ran += 1)
    w.after(9)
    ran shouldBe 0
    w.after(1)
    ran shouldBe 1
    w.after(600)
    ran shouldBe 1
    w.runs shouldBe 0
  }
}
