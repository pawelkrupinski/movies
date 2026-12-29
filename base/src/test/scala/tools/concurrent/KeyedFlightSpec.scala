package tools.concurrent

import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class KeyedFlightSpec extends AnyFlatSpec with Matchers {
  private val timeout = _root_.tools.SpecTimeouts.Io.toMillis

  "a KeyedFlight" should "give an ask that joins a running read that read's answer, reading once" in {
    val flight  = new KeyedFlight[String, Int](-1, KeyedFlight.Answers.Freed)
    val reads   = new AtomicInteger()
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val joiner  = new AtomicReference[Thread]()
    val pool    = Executors.newFixedThreadPool(2)
    try {
      val first = pool.submit(() => flight.once("k") { reads.incrementAndGet(); started.countDown(); release.await(timeout, TimeUnit.MILLISECONDS); 7 })
      started.await(timeout, TimeUnit.MILLISECONDS) shouldBe true
      val second = pool.submit(() => { joiner.set(Thread.currentThread()); flight.once("k") { reads.incrementAndGet(); 9 } })
      // the second ask is parked on the first's read before it ends
      val deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(timeout)
      while Option(joiner.get).forall(_.getState != Thread.State.WAITING) && System.nanoTime() < deadline do Thread.onSpinWait()
      release.countDown()
      first.get(timeout, TimeUnit.MILLISECONDS) shouldBe 7
      second.get(timeout, TimeUnit.MILLISECONDS) shouldBe 7
      reads.get shouldBe 1
    } finally { pool.shutdown(); pool.awaitTermination(timeout, TimeUnit.MILLISECONDS) }
  }

  it should "free the key once a read ends, unless it keeps its answers" in {
    val fresh = new KeyedFlight[String, Int](-1, KeyedFlight.Answers.Freed)
    fresh.once("k")(1) shouldBe 1
    fresh.once("k")(2) shouldBe 2
    val kept = new KeyedFlight[String, Int](-1, KeyedFlight.Answers.Kept)
    kept.once("k")(1) shouldBe 1
    kept.once("k")(2) shouldBe 1
  }

  it should "pass a thrown read to its asker and the unknown answer to a later ask that kept it" in {
    val kept = new KeyedFlight[String, Int](-1, KeyedFlight.Answers.Kept)
    an[IllegalStateException] should be thrownBy kept.once("k")(throw new IllegalStateException("down"))
    kept.once("k")(5) shouldBe -1
  }
}
