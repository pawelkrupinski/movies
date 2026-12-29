package tools.concurrent

import java.util.concurrent.{CompletableFuture, CountDownLatch, Executors, TimeUnit}

import scala.concurrent.Await

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import _root_.tools.{DedicatedThreads, Eventually, SpecTimeouts}

class SerialRunnerSpec extends AnyFlatSpec with Matchers {
  private val pool = Executors.newFixedThreadPool(2)

  "SerialRunner" should "run a task submitted from inside a running task at once, as the monitor it replaces was reentrant" in {
    val runner = new SerialRunner
    runner.run(runner.run(1) + 1) shouldBe 2
  }

  it should "run a task SUBMITTED from inside a running task at once, before the running one goes on" in {
    val runner = new SerialRunner
    val order  = new java.util.concurrent.ConcurrentLinkedQueue[String]
    runner.submit { runner.submit(order.add("nested")); order.add("after"); () }
    order.toArray.toSeq shouldBe Seq("nested", "after")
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

  /** A thread draining `runner` inside `held`'s task, and a second caller's `behind` queued behind it. */
  private def heldWithOneBehind(runner: SerialRunner)(held: CountDownLatch => Unit)(behind: => Int): (Thread, CompletableFuture[Int]) = {
    val inside   = new CountDownLatch(1)
    val draining = DedicatedThreads.started(() => try runner.run(held(inside)) catch { case _: InterruptedException => () })
    inside.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    val answer  = new CompletableFuture[Int]
    val waiting = DedicatedThreads.started(() => { answer.complete(runner.run(behind)); () })
    Eventually.eventually(waiting.getState shouldBe Thread.State.WAITING)
    (draining, answer)
  }

  // Record scrape fixtures #247: a slug probe interrupted while it drained left the probe queued behind it waiting for ever.
  it should "run the task queued behind one whose thread is interrupted" in {
    val (draining, answer) = heldWithOneBehind(new SerialRunner) { inside => inside.countDown(); new CountDownLatch(1).await() }(2)
    draining.interrupt()
    answer.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe 2
  }

  it should "answer a caller whose task ran on another caller's thread when that thread was interrupted" in {
    val release = new CountDownLatch(1)
    val starts  = new java.util.concurrent.atomic.AtomicInteger
    val (draining, answer) = heldWithOneBehind(new SerialRunner) { inside => inside.countDown(); release.await() } {
      if starts.incrementAndGet() == 1 then new CountDownLatch(1).await()   // on the draining thread: its interrupt ends this wait
      2
    }
    release.countDown()
    Eventually.eventually(starts.get shouldBe 1)
    draining.interrupt()
    answer.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe 2
    starts.get shouldBe 2
  }

  it should "run the task queued behind a submitted one that fails, whose failure the draining caller gets" in {
    val runner          = new SerialRunner
    val inside, release = new CountDownLatch(1)
    val behind          = new CountDownLatch(1)
    val draining = DedicatedThreads.future(runner.run { inside.countDown(); release.await() })
    inside.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    runner.submit(throw new IllegalStateException("boom"))
    runner.submit(behind.countDown())
    release.countDown()
    an[IllegalStateException] should be thrownBy Await.result(draining, SpecTimeouts.Io)
    behind.getCount shouldBe 0
  }
}
