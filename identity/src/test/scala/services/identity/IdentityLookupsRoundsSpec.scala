package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.SpecTimeouts

import java.util.concurrent.{ExecutorService, Executors}
import scala.collection.mutable

/** How a round's questions of one kind are asked ([[IdentityLookups.Round]]): announced together and asked one by one, asked
 *  side by side on a pool, or held already and only asked. */
class IdentityLookupsRoundsSpec extends AnyFlatSpec with Matchers {
  private def withPool[A](threads: Int)(body: ExecutorService => A): A = {
    val pool = Executors.newFixedThreadPool(threads)
    try body(pool)
    finally { pool.shutdown(); pool.awaitTermination(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) }
  }

  "a round asked one by one" should "announce its questions together, then ask each, and do neither for none" in {
    val events = mutable.Buffer.empty[String]
    val none   = IdentityLookups.OneByOne("pages", Seq.empty[Int], q => events += s"announce $q", q => { events += s"ask $q"; q })
    val two    = IdentityLookups.OneByOne("pages", Seq(1, 2), q => events += s"announce $q", q => { events += s"ask $q"; q * 10 })
    (none, two, events.toSeq) shouldBe (Map.empty, Map(1 -> 10, 2 -> 20), Seq("announce List(1, 2)", "ask 1", "ask 2"))
  }

  "a round asked side by side" should "announce together and ask each question on the pool, the answers as one by one gives them" in {
    withPool(2) { pool =>
      val announced = mutable.Buffer.empty[Seq[Int]]
      val threads   = new java.util.concurrent.ConcurrentLinkedQueue[String]
      val answers   = IdentityLookups.sideBySide(pool)("records", Seq(1, 2, 3), announced += _, q => { threads.add(Thread.currentThread.getName); q * 10 })
      (answers, announced.toSeq, threads.size, threads.toArray.exists(_.toString.startsWith("pool-"))) shouldBe
        (Map(1 -> 10, 2 -> 20, 3 -> 30), Seq(Seq(1, 2, 3)), 3, true)
    }
  }

  it should "throw the error a failed ask threw, not the pool's wrapper of it" in {
    withPool(2) { pool =>
      val refused = intercept[IllegalStateException](
        IdentityLookups.sideBySide(pool)("records", Seq(1, 2), _ => (), q => if q == 2 then throw new IllegalStateException("no record") else q))
      refused.getMessage shouldBe "no record"
    }
  }

  "a round of held answers" should "ask each question in turn and announce none" in {
    val announced = mutable.Buffer.empty[Seq[Int]]
    IdentityLookups.Held("pages", Seq(1, 2), announced += _, q => q + 1) shouldBe Map(1 -> 2, 2 -> 3)
    announced.toSeq shouldBe Nil
  }
}
