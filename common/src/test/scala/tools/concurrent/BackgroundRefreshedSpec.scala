package tools.concurrent

import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.ExecutionContext

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import _root_.tools.SpecTimeouts

class BackgroundRefreshedSpec extends AnyFlatSpec with Matchers {
  private given ExecutionContext = ExecutionContext.fromExecutor(java.util.concurrent.Executors.newCachedThreadPool())

  private val never: Int => Boolean  = _ => false
  private val always: Int => Boolean = _ => true

  private final class Held {
    val read   = new AtomicInteger(0)
    val failed = new LinkedBlockingQueue[Throwable]
    val seen   = new LinkedBlockingQueue[Int]
    val value  = new BackgroundRefreshed[Int](SpecTimeouts.Io, seen.add(_), failed.add(_))
    def next(): Int = read.incrementAndGet()
  }

  "get" should "wait for the first read, then serve a fresh value without reading again" in {
    val held = new Held
    held.value.get(never)(held.next()) shouldBe 1
    held.value.get(never)(held.next()) shouldBe 1
    held.read.get() shouldBe 1
  }

  it should "serve a stale value at once and re-read behind it, handing the read to onRead" in {
    val held = new Held
    held.value.get(always)(held.next()) shouldBe 1
    held.value.get(always)(held.next()) shouldBe 1
    // Each read is handed over once, but the hand-overs run on pool threads in no promised order (the snapshot's
    // saves compare takenAt for that reason): take both, whichever came first.
    val handedOver = Seq.fill(2)(held.seen.poll(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS))
    handedOver.sorted shouldBe Seq(1, 2)
    held.value.peek shouldBe Some(2)
  }

  it should "keep the value and report when a re-read fails, and throw when the first read fails" in {
    val held = new Held
    an[IllegalStateException] should be thrownBy held.value.get(always)(throw new IllegalStateException("down"))
    held.value.get(always)(held.next()) shouldBe 1
    held.value.get(always)(throw new IllegalStateException("down")) shouldBe 1
    held.failed.poll(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) should not be null
    held.failed.poll(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) should not be null
    held.value.peek shouldBe Some(1)
  }

  // A stale get that reaches the refresh after the read in flight has landed: that read answered its staleness.
  it should "start no second read for a staleness the read in flight has answered meanwhile" in {
    val held = new Held
    held.value.seed(41)
    val gate = new java.util.concurrent.CountDownLatch(1)
    held.value.get(always) { gate.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS); held.next() } shouldBe 41   // one read starts
    val landedMeanwhile: Int => Boolean = _ => {
      gate.countDown()                                                    // the read in flight finishes...
      held.seen.poll(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)     // ...publishes, clears, hands over
      true
    }
    held.value.get(landedMeanwhile)(held.next()) shouldBe 41
    held.read.get() shouldBe 1
    held.value.peek shouldBe Some(1)
  }

  "seed" should "start from a value unless one is held" in {
    val held = new Held
    held.value.seed(5)
    held.value.seed(6)
    held.value.get(never)(held.next()) shouldBe 5
    held.read.get() shouldBe 0
  }

  "refreshIf" should "read when stale or empty and leave a fresh value alone" in {
    val held = new Held
    scala.concurrent.Await.result(held.value.refreshIf(never)(held.next()), SpecTimeouts.Io)
    held.value.peek shouldBe Some(1)
    scala.concurrent.Await.result(held.value.refreshIf(never)(held.next()), SpecTimeouts.Io)
    held.read.get() shouldBe 1
    scala.concurrent.Await.result(held.value.refreshIf(always)(held.next()), SpecTimeouts.Io)
    held.value.peek shouldBe Some(2)
  }
}
