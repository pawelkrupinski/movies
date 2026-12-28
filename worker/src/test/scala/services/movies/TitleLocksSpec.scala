package services.movies

import _root_.tools.DedicatedThreads
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.SpecTimeouts

/** The cache's per-title serialisation, deterministic: latches and the waiting thread's own state, no sleeps. */
class TitleLocksSpec extends AnyFlatSpec with Matchers {

  private def newCache() = new CaffeineMovieCache(new InMemoryMovieRepository(normalizer = SingleCountryNormalizer.titleNormalizer),
    normalizer = SingleCountryNormalizer.titleNormalizer, clock = _root_.tools.SpecClock.Pinned, stringPool = new _root_.models.StringPool).bootHydrated()

  private def started(body: => Unit): Thread = { DedicatedThreads.started(() => body) }

  private def awaitParked(thread: Thread): Unit = {
    val deadline = System.nanoTime() + SpecTimeouts.Io.toNanos
    while thread.getState != Thread.State.WAITING && System.nanoTime() < deadline do Thread.onSpinWait()
    thread.getState shouldBe Thread.State.WAITING
  }

  /** A thread inside Dune's lock, and the latch that lets it go. */
  private def holdingDune(cache: CaffeineMovieCache): (Thread, CountDownLatch) = {
    val inside  = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val holder  = started(cache.withTitleLock("Dune")({ inside.countDown(); release.await() }))
    inside.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    (holder, release)
  }

  "withTitleLock" should "hold a second writer of the same title out until the first lets go" in {
    val cache            = newCache()
    val secondIn         = new AtomicBoolean(false)
    val (first, release) = holdingDune(cache)
    val second = started(cache.withTitleLock("Dune")(secondIn.set(true)))
    awaitParked(second)
    secondIn.get shouldBe false
    release.countDown()
    second.join(SpecTimeouts.Io.toMillis); first.join(SpecTimeouts.Io.toMillis)
    secondIn.get shouldBe true
  }

  it should "treat spellings that normalise alike as one title" in {
    val cache            = newCache()
    val (first, release) = holdingDune(cache)
    val second = started(cache.withTitleLock("DUNE")(()))
    awaitParked(second)
    release.countDown(); second.join(SpecTimeouts.Io.toMillis); first.join(SpecTimeouts.Io.toMillis)
    second.isAlive shouldBe false
  }

  it should "release the lock when the body throws" in {
    val cache = newCache()
    intercept[IllegalStateException](cache.withTitleLock("Dune")(throw new IllegalStateException("boom")))
    val done = new AtomicBoolean(false)
    started(cache.withTitleLock("Dune")(done.set(true))).join(SpecTimeouts.Io.toMillis)
    done.get shouldBe true
  }

  it should "hold no lock per title: ten thousand titles later it still answers (a fixed set of locks, no map that grows)" in {
    val cache = newCache()
    (1 to 10000).foreach(i => cache.withTitleLock(s"Film $i")(()))
    cache.withTitleLock("Dune")(1) shouldBe 1
  }
}
