package tools.concurrent

import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, Executors, TimeUnit}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class StripedSerialSpec extends AnyFlatSpec with Matchers {
  private val pool    = Executors.newFixedThreadPool(3)
  private val timeout = _root_.tools.SpecTimeouts.Io.toMillis
  private def await(latch: CountDownLatch): Unit = latch.await(timeout, TimeUnit.MILLISECONDS) shouldBe true

  "StripedSerial" should "run one key's tasks one at a time, in submission order, the second waiting while the first is mid-write" in {
    val serial = new StripedSerial()
    val inside, release, secondQueued = new CountDownLatch(1)
    val order = new ConcurrentLinkedQueue[String]
    val first = pool.submit[Unit](() => serial.run("title") { inside.countDown(); await(release); order.add("first"); () })
    await(inside)
    val second = pool.submit[Unit](() => { secondQueued.countDown(); serial.run("title") { order.add("second"); () } })
    await(secondQueued)
    order.isEmpty shouldBe true
    release.countDown()
    first.get(timeout, TimeUnit.MILLISECONDS); second.get(timeout, TimeUnit.MILLISECONDS)
    order.toArray.toSeq shouldBe Seq("first", "second")
  }

  it should "let another key's task run while one key's task is held mid-write" in {
    val serial = new StripedSerial()
    val inside, release = new CountDownLatch(1)
    val held = pool.submit[Unit](() => serial.run("a") { inside.countDown(); await(release); () })
    await(inside)
    serial.run("b")(42) shouldBe 42
    release.countDown()
    held.get(timeout, TimeUnit.MILLISECONDS)
  }

  it should "run a task of the same stripe submitted from inside a running task at once, and hand back its failure" in {
    val serial = new StripedSerial()
    serial.run("a")(serial.run("a")(1) + 1) shouldBe 2
    an[IllegalStateException] should be thrownBy serial.run("a")(throw new IllegalStateException("boom"))
    serial.run("a")(3) shouldBe 3
  }
}
