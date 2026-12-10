package tools

import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicInteger

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.Await

class RememberedOutcomesSpec extends AnyFlatSpec with Matchers {

  "RememberedOutcomes" should "ask once per key, replaying its value or its failure" in {
    val asks     = new AtomicInteger
    val outcomes = new RememberedOutcomes[String, Int]
    def failing  = outcomes.once("gone") { asks.incrementAndGet(); throw new java.io.IOException("down") }

    Seq.fill(2)(outcomes.once("a")(asks.incrementAndGet())) shouldBe Seq(1, 1)
    the[java.io.IOException] thrownBy failing should be theSameInstanceAs (the[java.io.IOException] thrownBy failing)
    asks.get shouldBe 2
  }

  it should "let an ask that waited on an interrupted one make its own" in {
    val outcomes = new RememberedOutcomes[String, Int]
    val inside   = new CountDownLatch(1)
    val cut      = DedicatedThreads.started(() =>
      try { outcomes.once("a") { inside.countDown(); new CountDownLatch(1).await(); 1 }; () }
      catch { case _: InterruptedException => () })
    inside.await()
    val waiter   = new java.util.concurrent.atomic.AtomicReference[Thread]
    val waiting  = DedicatedThreads.future { waiter.set(Thread.currentThread); outcomes.once("a")(2) }
    Eventually.eventually(Option(waiter.get).map(_.getState) shouldBe Some(Thread.State.WAITING))

    cut.interrupt()
    Await.result(waiting, SpecTimeouts.Io) shouldBe 2
    outcomes.once("a")(3) shouldBe 2
  }
}
