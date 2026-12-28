package services.identityprojection

import java.util.concurrent.ConcurrentLinkedQueue

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A count off the projection's path: the latest submission alone waits, one that came while it counted is handed on, and
 *  a heap under pressure or a failing count counts nothing. */
class OffThreadCountSpec extends AnyFlatSpec with Matchers {
  private val loggerName = "test.off-thread-count"
  private val logger     = play.api.Logger(loggerName)

  private final class Queued {
    private val tasks = new ConcurrentLinkedQueue[Runnable]
    val runner: java.util.concurrent.Executor = task => { tasks.add(task); () }
    def drain(): Unit = Iterator.continually(tasks.poll()).takeWhile(_ != null).foreach(_.run())
  }

  "A count" should "count the latest submission alone, and the one that came while it counted next" in {
    val queued  = new Queued
    val counted = scala.collection.mutable.ListBuffer.empty[Int]
    lazy val count: OffThreadCount[Int] = new OffThreadCount[Int]("test count", logger, queued.runner, () => false)(n => {
      counted += n
      if n == 2 then count.submit(3)
    })
    count.submit(1)
    count.submit(2)
    queued.drain()
    counted.toSeq shouldBe Seq(2, 3)
  }
}
