package services.identity.staging

import java.util.concurrent.{CyclicBarrier, Executors, TimeUnit}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** The staging feed: a bounded first-in-first-out buffer that lets its oldest go past the capacity and counts them, and
 *  that the projection's threads offer to while the publisher drains — no change counted twice or lost uncounted. */
class ChangeFeedSpec extends AnyFlatSpec with Matchers {

  "a change feed" should "let its oldest go past the capacity, count them, and empty on a drain" in {
    val feed = new ChangeFeed[Int](3)
    feed.offer(1 to 5)
    feed.drain() shouldBe ChangeFeed.Drained(Vector(3, 4, 5), 2)
    feed.drain() shouldBe ChangeFeed.Drained(Vector.empty, 0)
    feed.offer(Seq(6))
    thePoint {
      feed.drain() shouldBe ChangeFeed.Drained(Vector(6), 0)
    }
  }

  it should "account for every change offered from many threads at once: drained or counted as let go" in {
    val (threads, each, capacity) = (8, 2000, 100)
    val feed    = new ChangeFeed[Int](capacity)
    val start   = new CyclicBarrier(threads + 1)
    val pool    = Executors.newFixedThreadPool(threads)
    val offered = (0 until threads).map(t => pool.submit((() => { start.await(); (0 until each).foreach(i => feed.offer(Seq(t * each + i))) }): Runnable))
    start.await()
    // drained as they come, the publisher's way, while the offers go on
    var drained = Vector.empty[ChangeFeed.Drained[Int]]
    while (!offered.forall(_.isDone)) drained :+= feed.drain()
    offered.foreach(_.get(tools.SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS))
    drained :+= feed.drain()
    pool.shutdown()
    val changes = drained.flatMap(_.changes)
    thePoint {
      changes.size + drained.map(_.dropped).sum shouldBe threads * each
      changes.distinct.size shouldBe changes.size
      drained.last.changes.size should be <= capacity
      // each thread's changes come out in the order it offered them
      changes.groupBy(_ / each).values.foreach(own => own shouldBe own.sorted)
    }
  }
}
