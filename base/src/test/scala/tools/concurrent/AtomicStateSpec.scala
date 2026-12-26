package tools.concurrent

import java.util.concurrent.{CyclicBarrier, Executors, TimeUnit}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AtomicStateSpec extends AnyFlatSpec with Matchers {
  "AtomicState.modify" should "answer what the change computed and keep the next value" in {
    val state = new AtomicState(Vector(1))
    state.modify(v => (v :+ 2, v.size)) shouldBe 1
    state.get shouldBe Vector(1, 2)
  }

  "AtomicState.update" should "keep the changed value" in {
    val state = new AtomicState(Vector(1))
    state.update(_ :+ 2)
    state.get shouldBe Vector(1, 2)
  }

  "AtomicState.modify" should "lose no update when two callers race (the loser retries over the winner's value)" in {
    val pool = Executors.newFixedThreadPool(2)
    try {
      val state   = new AtomicState(0)
      val barrier = new CyclicBarrier(2)
      val both    = (1 to 2).map(_ => pool.submit[Unit](() => { barrier.await(); (1 to 5000).foreach(_ => state.modify(n => (n + 1, ()))) }))
      both.foreach(_.get(_root_.tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS))
      state.get shouldBe 10000
    } finally pool.shutdownNow()
  }
}
