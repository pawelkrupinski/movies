package services.movies

import _root_.tools.DedicatedThreads
import models.FilmId

import tools.SpecTimeouts

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.{CountDownLatch, TimeUnit}
import tools.ThePoint.thePoint

/** The fence a change-stream read must pass before the cache stores it: refused when a
 *  local write of the film was in flight at the read, or began after it. */
class FilmWriteFenceSpec extends AnyFlatSpec with Matchers {

  private val film = FilmId("film|2026")

  private def applies(fence: FilmWriteFence, mark: Long): Boolean = fence.ifUndisturbed(film, mark)(())

  "FilmWriteFence" should "apply a read no write disturbed" in {
    val fence = new FilmWriteFence()
    thePoint {
      applies(fence, fence.mark(film)) shouldBe true
    }
  }

  it should "apply a read taken after a write finished" in {
    val fence = new FilmWriteFence()
    fence.writing(film)(())
    thePoint {
      applies(fence, fence.mark(film)) shouldBe true
    }
  }

  it should "refuse a read taken before a write that began since" in {
    val fence = new FilmWriteFence()
    val mark  = fence.mark(film)
    fence.writing(film)(())
    thePoint {
      applies(fence, mark) shouldBe false
    }
  }

  it should "refuse a read taken while a write was in flight, even once the write has finished" in {
    val fence = new FilmWriteFence()
    val mark  = fence.writing(film)(fence.mark(film))
    thePoint {
      mark shouldBe FilmWriteFence.InFlight
      applies(fence, mark) shouldBe false
    }
  }

  it should "mark every film at once, refusing only the ones written since" in {
    val fence = new FilmWriteFence()
    val other = "other|2026"
    val marks = fence.markAll()
    fence.writing(film)(())
    thePoint {
      fence.ifUndisturbed(film, marks.of(film))(()) shouldBe false
      fence.ifUndisturbed(FilmId(other), marks.of(FilmId(other)))(()) shouldBe true
      fence.writing(film)(fence.markAll().of(film)) shouldBe FilmWriteFence.InFlight
    }
  }

  it should "not run the apply it refuses" in {
    val fence = new FilmWriteFence()
    val mark  = fence.mark(film)
    fence.writing(film)(())
    var ran = false
    fence.ifUndisturbed(film, mark) { ran = true }
    thePoint {
      ran shouldBe false
    }
  }

  it should "always apply an unfenced delivery — one made synchronously with the write itself" in {
    val fence = new FilmWriteFence()
    thePoint {
      fence.writing(film)(applies(fence, FilmWriteFence.Unfenced)) shouldBe true
    }
  }

  it should "leave another film's reads alone" in {
    val fence = new FilmWriteFence()
    val other = "other|2026"
    val mark  = fence.mark(FilmId(other))
    fence.writing(film)(())
    // Different stripes unless the two ids collide — pick a stripe count where they don't.
    thePoint {
      Math.floorMod(film.value.hashCode, FilmWriteFence.DefaultStripes) should not be
        Math.floorMod(other.hashCode, FilmWriteFence.DefaultStripes)
      fence.ifUndisturbed(FilmId(other), mark)(()) shouldBe true
    }
  }

  // A stripe is shared by many films, and another film's write rings only ITS OWN event: a read
  // of this film refused for it would never be re-delivered, leaving the cache on the older row
  // until the backstop rehydrate hours later. One stripe makes every film collide.
  it should "apply a read whose only disturbance was another film's write on the same stripe" in {
    val fence = new FilmWriteFence(stripes = 1)
    val other = FilmId("other|2026")
    val mark  = fence.mark(film)
    fence.writing(other)(())
    thePoint {
      applies(fence, mark) shouldBe true
    }
  }

  it should "apply a read taken while only another film's write on the same stripe was in flight" in {
    val fence = new FilmWriteFence(stripes = 1)
    val other = FilmId("other|2026")
    val mark  = fence.writing(other)(fence.mark(film))
    thePoint {
      mark should not be FilmWriteFence.InFlight
      fence.writing(other)(applies(fence, mark)) shouldBe true
      fence.writing(other)(fence.markAll().of(film)) should not be FilmWriteFence.InFlight
    }
  }

  it should "still refuse a read of a film written since, among other films' writes on its stripe" in {
    val fence = new FilmWriteFence(stripes = 1)
    val mark  = fence.mark(film)
    fence.writing(FilmId("a|2026"))(())
    fence.writing(film)(())
    fence.writing(FilmId("b|2026"))(())
    thePoint {
      applies(fence, mark) shouldBe false
    }
  }

  it should "refuse, conservatively, once more writes landed on the stripe than it remembers" in {
    val fence = new FilmWriteFence(stripes = 1)
    val mark  = fence.mark(film)
    (0 to FilmWriteFence.RememberedWrites).foreach(i => fence.writing(FilmId(s"other$i|2026"))(()))
    thePoint {
      applies(fence, mark) shouldBe false
    }
  }

  // The check and the apply are one step with respect to a write's START: a write that
  // begins while a read is being applied waits for that apply, then overwrites it.
  it should "hold a write's start until an apply already under way has finished" in {
    val fence    = new FilmWriteFence()
    val applying = new CountDownLatch(1)
    val release  = new CountDownLatch(1)
    val order    = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    val mark     = fence.mark(film)
    val apply = DedicatedThreads.unstarted(() => { fence.ifUndisturbed(film, mark) {
      applying.countDown(); release.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS); order.add("applied")
    }; () })
    apply.start()
    applying.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    val write = DedicatedThreads.unstarted(() => fence.writing(film) { order.add("wrote"); () })
    write.start()
    // The write is parked on the stripe's lock, not running. Bounded by Settle, not a few
    // seconds: on a loaded machine the write thread can sit RUNNABLE, unscheduled, past 5s.
    // A write that ran straight through (a broken fence) is TERMINATED: stop waiting and fail
    // now. Polled every millisecond, not spun, so the wait yields the CPU the write needs.
    val deadline = System.nanoTime() + SpecTimeouts.Settle.toNanos
    def settled  = Set(Thread.State.WAITING, Thread.State.TERMINATED).contains(write.getState)
    while (!settled && System.nanoTime() < deadline) java.util.concurrent.locks.LockSupport.parkNanos(1_000_000L)
    write.getState shouldBe Thread.State.WAITING
    order.isEmpty shouldBe true
    release.countDown()
    apply.join(SpecTimeouts.Io.toMillis); write.join(SpecTimeouts.Io.toMillis)
    thePoint {
      order.toArray.toSeq shouldBe Seq("applied", "wrote")
    }
  }
}
