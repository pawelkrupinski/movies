package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.Await

class AdaptiveLimitSpec extends AnyFlatSpec with Matchers {

  "An adaptive limit" should "halve on request and never go below one" in {
    val limit = new AdaptiveLimit(8)
    limit.current shouldBe 8
    Seq(limit.halve(), limit.halve(), limit.halve(), limit.halve(), limit.halve()) shouldBe Seq(4, 2, 1, 1, 1)
    limit.current shouldBe 1
  }

  it should "hold a newcomer back, once halved to the holders it has, until one of them lets go" in {
    val limit = new AdaptiveLimit(2)
    limit.acquire()
    limit.halve() shouldBe 1
    val order    = new ConcurrentLinkedQueue[String]
    val newcomer = new AtomicReference[Thread]
    val finished = DedicatedThreads.future { newcomer.set(Thread.currentThread); limit.acquire(); order.add("newcomer in"); limit.release() }
    Eventually.poll(pollMs = 1)(Option(newcomer.get).exists(_.getState == Thread.State.WAITING)) shouldBe true
    order.add("holder out"); limit.release()
    Await.result(finished, SpecTimeouts.Io)
    order.toArray.toSeq shouldBe Seq("holder out", "newcomer in")
  }

  it should "let a start of zero or less through as one" in {
    val limit = new AdaptiveLimit(0)
    limit.current shouldBe 1
    limit.acquire(); limit.release()
  }
}
