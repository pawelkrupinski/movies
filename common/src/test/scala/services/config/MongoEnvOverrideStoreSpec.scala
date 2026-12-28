package services.config

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.{CountDownLatch, CyclicBarrier, Executors, TimeUnit}

import scala.util.{Success, Try}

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

  "a refresh that read the collection before a flip" should "not overwrite the flip" in {
    val readStarted = new CountDownLatch(1)
    val flipDone    = new CountDownLatch(1)
    val before      = Map("KINOWO_OLD" -> "1")
    val documents = new OverrideDocuments {
      private var reads = 0
      def readAll(): Try[Map[String, String]] = {
        reads += 1
        // the first read is the refresh, taken before the flip is written (building the store reads nothing)
        if reads == 1 then { readStarted.countDown(); flipDone.await(tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) }
        Success(before)
      }
      def put(key: String, value: String): Try[Unit] = Success(())
      def remove(key: String): Try[Unit] = Success(())
    }
    val store = new MongoEnvOverrideStore(Seq(documents))
    val pool  = Executors.newSingleThreadExecutor()
    try {
      val refreshed = pool.submit(new java.util.concurrent.Callable[Boolean] { def call(): Boolean = store.refresh() })
      readStarted.await(tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS)
      store.set("KINOWO_NEW", "on"); store.clear("KINOWO_OLD")
      flipDone.countDown()
      refreshed.get(tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    } finally pool.shutdownNow()

    store.all() shouldBe Map("KINOWO_NEW" -> "on")
  }
}
