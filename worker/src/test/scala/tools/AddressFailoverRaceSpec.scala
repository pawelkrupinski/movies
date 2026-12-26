package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.AddressFailoverCases.{both, dead, live, policy, t0}

/** The one [[AddressFailoverSpec]] case that needs a thread pool and a bounded wait (testkit's, which http's specs cannot reach). */
class AddressFailoverRaceSpec extends AnyFlatSpec with Matchers {
  "connectFailed" should "blame each address once when two connects begun together fail together" in {
    val failers = java.util.concurrent.Executors.newFixedThreadPool(2)
    SpecPool.shuttingDown(failers) {
      (1 to 2000).foreach { round =>
        val failover = new AddressFailover(new MutableClock(t0.plusSeconds(1)), FailoverMode.Active)
        failover.lookup("race.example", policy, both)
        val barrier = new java.util.concurrent.CyclicBarrier(2)
        val two = (1 to 2).map(_ => failers.submit(() => { barrier.await(); failover.connectFailed("race.example", t0) }))
        two.foreach(_.get(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS))
        withClue(s"round $round: both began at t0 against the same dead address, so only it is unreachable: ") {
          failover.lookup("race.example", policy, both) shouldBe Seq(live, dead)
        }
      }
    }
  }
}
