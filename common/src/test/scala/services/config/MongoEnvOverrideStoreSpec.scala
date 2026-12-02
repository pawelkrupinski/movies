package services.config

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.{CyclicBarrier, Executors, TimeUnit}

class MongoEnvOverrideStoreSpec extends AnyFlatSpec with Matchers {

  "flips made from racing request threads" should "all land in the local overrides" in {
    val store    = new MongoEnvOverrideStore(None)
    val threads  = 4
    val perFlip  = 2000
    val barrier  = new CyclicBarrier(threads)
    val pool     = Executors.newFixedThreadPool(threads)
    try {
      val done = (0 until threads).map { t =>
        pool.submit(new Runnable {
          def run(): Unit = { barrier.await(); (0 until perFlip).foreach(i => store.set(s"KINOWO_$t-$i", "on")) }
        })
      }
      done.foreach(_.get(tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS))
    } finally pool.shutdownNow()

    store.all().size shouldBe threads * perFlip
  }

  "clear" should "drop only its key" in {
    val store = new MongoEnvOverrideStore(None)
    store.set("KINOWO_A", "1"); store.set("KINOWO_B", "2")
    store.clear("KINOWO_A")
    store.all() shouldBe Map("KINOWO_B" -> "2")
  }
}
