package tools.concurrent

import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SerialRunnerSpec extends AnyFlatSpec with Matchers {
  private val pool = Executors.newFixedThreadPool(2)

  "SerialRunner" should "run a task submitted from inside a running task at once, as the monitor it replaces was reentrant" in {
    val runner = new SerialRunner
    runner.run(runner.run(1) + 1) shouldBe 2
  }

  it should "rethrow a task's failure to the caller that waited for it, and keep draining" in {
    val runner = new SerialRunner
    an[IllegalStateException] should be thrownBy runner.run(throw new IllegalStateException("boom"))
    runner.run(3) shouldBe 3
  }

  it should "hand a task to the thread already draining and return without waiting for it" in {
    val runner = new SerialRunner
    val inside, release = new CountDownLatch(1)
    val order = new java.util.concurrent.ConcurrentLinkedQueue[String]
    val draining = pool.submit[Unit](() => runner.run { inside.countDown(); release.await(_root_.tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS); order.add("first"); () })
    inside.await(_root_.tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    runner.submit { order.add("second"); () }     // returns at once: the draining thread runs it after the first
    order.isEmpty shouldBe true
    release.countDown()
    draining.get(_root_.tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
    order.toArray.toSeq shouldBe Seq("first", "second")
  }
}
